# Pure Self 3.0 evaluator kernel, written as a normal Stage-0 `{ std, org }:` module.
{ std, org }:
let
  mirrorSeal = std.Seal {
    label = "STOP! Do not manually inspect me! Feed me to std.debug.inspect";
    error = "std.kernel: sealed mirror";
  };

  unsealMirror = mirrorSeal.unsealAttribute "__mirror";
in
{
  std.__builtins = std.kernel.expression.atom builtins;

  std.kernel = {
    expression = {
      make = kind: fields: fields // { __self = kind; };
      is = std.Attrs.containsKey "__self";
      empty = std.kernel.expression.make "empty" { };
      object =
        fn:
        if (fn ? __self) && fn.__self == "object" then
          fn
        else
          std.kernel.expression.make "object" { inherit fn; };
      module =
        fn:
        if (fn ? __self) && fn.__self == "module" then
          fn
        else
          std.kernel.expression.make "module" { inherit fn; };
      merge =
        right: left:
        std.kernel.expression.make "merge" {
          fst = left;
          snd = right;
        };
      resend = fn: std.kernel.expression.make "resend" { inherit fn; };
      atom = value: std.kernel.expression.make "atom" { inherit value; };
      metadata = metadata: value: std.kernel.expression.make "metadata" { inherit metadata value; };
    };

    implicitAtoms = {
      evaluated = std.kernel.isObject;
      tag = std.Attrs.containsKey "__tag";
      derivation = attrs: builtins.isAttrs attrs && (attrs ? type) && attrs.type == "derivation";
    };

    isObject = value: unsealMirror value |> std.Option.mapOr false (std.Function.const true);
    isAtom = value: std.kernel.implicitAtoms |> std.Attrs.values |> std.List.any (pred: pred value);

    slot = {
      isParent = std.String.endsWith "-";
      isInternal = std.String.startsWith "__";
      isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isInternal name;
      isDefined = name: !std.kernel.slot.isParent name && name != "__mirror";
      renderPath = path: "." + (path |> std.String.join ".");

      names =
        layers:
        layers
        |> std.List.filterMap (
          { body, ... }: (body.kind == "attrs") |> std.Bool.thenSome (body.value |> std.Attrs.keys)
        )
        |> std.List.flatten
        |> std.List.unique;

      definitions =
        slotName: layers:
        layers
        |> std.List.filterMap (
          entry:
          if entry.body.kind == "attrs" then
            entry.body.value
            |> std.Attrs.get slotName
            |> std.Option.map (
              std.kernel.definition.flatten {
                inherit (entry) parentDepth source;
              }
            )
          else
            std.Option.None
        )
        |> std.List.flatten;
    };

    definition = {
      body = {
        attrs = value: {
          kind = "attrs";
          inherit value;
        };
        object = fn: {
          kind = "object";
          inherit fn;
        };
        module = fn: {
          kind = "module";
          inherit fn;
        };
        resend = fn: {
          kind = "resend";
          inherit fn;
        };
        atom = value: {
          kind = "atom";
          inherit value;
        };
      };

      isObject = { body, ... }: body.kind == "attrs" || body.kind == "object" || body.kind == "module";
      isResend = { body, ... }: body.kind == "resend";

      lessDepth = left: right: left.parentDepth < right.parentDepth;
      sameDepth = left: right: left.parentDepth == right.parentDepth;

      splitShallowest =
        entries:
        let
          minLayer = entries |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
          split = entries |> std.List.partition (std.kernel.definition.sameDepth minLayer);
        in
        {
          inherit minLayer;
          top = split.matched;
          rest = split.rest;
        };

      # Classifies a slot's definitions: if all non-resend definitions at the shallowest depth are objects,
      # returns `Some { objectDefinitions; resends; }` (shadowing any deeper non-object definitions).
      classifyObject =
        definitions:
        let
          split = definitions |> std.List.partition std.kernel.definition.isResend;
          resends = split.matched;
          nonResends = split.rest;
        in
        if std.List.isEmpty nonResends then
          std.Option.None
        else
          let
            shallow = std.kernel.definition.splitShallowest nonResends;
          in
          if shallow.top |> std.List.all std.kernel.definition.isObject then
            let
              nonObjects = nonResends |> std.List.filter (entry: !std.kernel.definition.isObject entry);
              objectDefinitions =
                if std.List.isEmpty nonObjects then
                  nonResends
                else
                  let
                    barrier = nonObjects |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                  in
                  nonResends
                  |> std.List.filter (
                    entry: std.kernel.definition.isObject entry && std.kernel.definition.lessDepth entry barrier
                  );
            in
            std.Option.Some { inherit objectDefinitions resends; }
          else
            std.Option.None;

      collectMetadata = definitions: definitions |> std.List.flatMap ({ metadata, ... }: metadata);

      attachMetadata =
        extraMetadata: entries:
        if std.List.isEmpty extraMetadata || std.List.isEmpty entries then
          entries
        else
          let
            first = std.List.head' entries;
            rest = std.List.tail' entries;
          in
          [ (first // { metadata = extraMetadata ++ first.metadata; }) ] ++ rest;

      flatten =
        {
          parentDepth ? 0,
          metadata ? std.List.empty,
          source ? std.Option.None,
        }:
        value:
        let
          entry = body: {
            inherit
              parentDepth
              metadata
              source
              body
              ;
          };
        in
        if !std.kernel.expression.is value then
          [
            (entry (
              if builtins.isAttrs value && !std.kernel.isAtom value then
                std.kernel.definition.body.attrs value
              else
                std.kernel.definition.body.atom value
            ))
          ]
        else
          std.Attrs.get value.__self {
            empty = std.List.empty;
            object = [ (entry (std.kernel.definition.body.object value.fn)) ];
            module = [ (entry (std.kernel.definition.body.module value.fn)) ];
            resend = [ (entry (std.kernel.definition.body.resend value.fn)) ];
            atom =
              let
                unwrap = inner: if (inner ? __self) && inner.__self == "atom" then unwrap inner.value else inner;
              in
              [ (entry (std.kernel.definition.body.atom (unwrap value.value))) ];
            merge =
              let
                next = {
                  inherit parentDepth source;
                };
              in
              (
                (value.fst |> std.kernel.definition.flatten next)
                ++ (value.snd |> std.kernel.definition.flatten next)
              )
              |> std.kernel.definition.attachMetadata metadata;
            metadata =
              let
                addedMetadata = value.metadata |> std.kernel.definition.flatten { inherit parentDepth source; };
              in
              value.value
              |> std.kernel.definition.flatten {
                inherit parentDepth source;
                metadata = metadata ++ addedMetadata;
              };
          }
          |> std.Option.expect' "std.kernel.definition.flatten: unknown __self kind '${toString value.__self}'";

      ofParent =
        resolved:
        unsealMirror resolved.target
        |> std.Option.mapOr (resolved.target |> std.kernel.definition.flatten { }) (
          { definitions, ... }: definitions
        );

      resolveWith =
        path: definitions:
        let
          step =
            remaining:
            if std.List.isEmpty remaining then
              std.Option.None
            else
              let
                shallow = std.kernel.definition.splitShallowest remaining;
              in
              if std.List.length shallow.top > 1 then
                throw (
                  "std.kernel: ambiguous slot ${std.kernel.slot.renderPath path}: ${toString (std.List.length shallow.top)} definitions "
                  + "at depth ${toString shallow.minLayer.parentDepth}; "
                  + "disambiguate by overriding on the child"
                )
              else
                let
                  winner = std.List.head' shallow.top;
                in
                if winner.body.kind == "resend" then
                  step shallow.rest
                  |> std.Option.expect' "std.kernel: resend used on ${std.kernel.slot.renderPath path} with no earlier definition"
                  |> (
                    { value, ... }:
                    std.Option.Some {
                      value = winner.body.fn value;
                      inherit (winner) parentDepth;
                    }
                  )
                else
                  std.Option.Some {
                    value =
                      if winner.body.kind == "object" then
                        std.kernel.expression.object winner.body.fn
                      else if winner.body.kind == "module" then
                        std.kernel.expression.module winner.body.fn
                      else
                        winner.body.value;
                    inherit (winner) parentDepth;
                  };
        in
        step definitions;

      resolve =
        path: definitions:
        std.kernel.definition.resolveWith path definitions
        |> std.Option.mapOr std.kernel.expression.empty ({ value, ... }: value);
    };

    runtime = {
      expandModule =
        root: entry:
        if entry.body.kind == "module" then
          entry.body.fn
          |> std.Function.callWith (root |> std.Option.unwrapOr { })
          |> std.kernel.definition.flatten {
            inherit (entry) parentDepth metadata source;
          }
        else
          [ entry ];

      collectLayers =
        {
          self,
          root,
          path,
        }:
        definitions:
        let
          expand = std.List.flatMap (
            entry:
            if entry.body.kind == "module" then
              std.kernel.runtime.expandModule root entry |> expand
            else if entry.body.kind == "object" then
              entry.body.fn self
              |> std.kernel.definition.flatten {
                inherit (entry) parentDepth source;
              }
              |> expand
              |> std.kernel.definition.attachMetadata entry.metadata
            else
              [ entry ]
          );

          # Self 3.0 diamond rule: walk the parent DAG and deduplicate visits to the same evaluated
          # ancestor object (by per-object identity token), keeping its deepest topological depth so
          # descendants always override their ancestors.
          collectTree =
            baseParentDepth: currDefinitions:
            let
              expanded = currDefinitions |> expand;
              resolvedParents =
                expanded
                |> std.kernel.slot.names
                |> std.List.filter std.kernel.slot.isParent
                |> std.List.filterMap (
                  slotName:
                  expanded
                  |> std.kernel.slot.definitions slotName
                  |> std.kernel.definition.resolveWith (path ++ [ slotName ])
                  |> std.Option.map (resolved: {
                    name = slotName;
                    value = {
                      inherit (resolved) parentDepth;
                      target = resolved.value;
                    };
                  })
                )
                |> std.Attrs.fromEntries;

              parentNodes =
                resolvedParents
                |> std.Attrs.entries
                |> std.List.flatMap (
                  { name, value }:
                  let
                    resolved = value;
                    childParentDepth = baseParentDepth + resolved.parentDepth + 1;
                    targetMirror = unsealMirror resolved.target;
                    childIdentity = targetMirror |> std.Option.map ({ identity, ... }: identity);
                    parentSource =
                      targetMirror
                      |> std.Option.flatMap (
                        { path, ... }: (!std.List.isEmpty path) |> std.Bool.thenSome (std.kernel.slot.renderPath path)
                      )
                      |> std.Option.unwrapOr name;
                    subtree = collectTree childParentDepth (std.kernel.definition.ofParent resolved);
                    nodeOwnDepth =
                      subtree.expanded
                      |> std.List.map ({ parentDepth, ... }: parentDepth)
                      |> std.List.min
                      |> std.Option.unwrapOr 0;
                  in
                  [
                    {
                      identity = childIdentity;
                      parentDepth = childParentDepth;
                      ownDepth = nodeOwnDepth;
                      source = parentSource;
                      entries = subtree.expanded;
                    }
                  ]
                  ++ subtree.parentNodes
                );
            in
            {
              inherit expanded resolvedParents parentNodes;
            };

          deduplicateParents = std.List.fold std.List.empty (
            acc: node:
            if node.identity == std.Option.None then
              acc ++ [ node ]
            else if acc |> std.List.any (existing: existing.identity == node.identity) then
              acc
              |> std.List.map (
                existing:
                if existing.identity == node.identity && existing.parentDepth < node.parentDepth then
                  node
                else
                  existing
              )
            else
              acc ++ [ node ]
          );

          tree = collectTree 0 definitions;
          parentLayers =
            tree.parentNodes
            |> deduplicateParents
            |> std.List.flatMap (
              node:
              node.entries
              |> std.List.map (
                entry:
                entry
                // {
                  parentDepth = entry.parentDepth + node.parentDepth;
                  source = std.Option.Some (
                    if entry.parentDepth == node.ownDepth then
                      node.source
                    else
                      entry.source |> std.Option.unwrapOr node.source
                  );
                }
              )
            );
        in
        {
          inherit (tree) expanded resolvedParents;
          layers = tree.expanded ++ parentLayers;
        };

      instantiate =
        {
          self,
          root,
          path,
          identity,
          definitions,
        }:
        let
          boundDefinitions = definitions |> std.List.flatMap (std.kernel.runtime.expandModule root);
          collected = boundDefinitions |> std.kernel.runtime.collectLayers { inherit path root self; };
          inherit (collected) layers;

          definedSlotNames =
            layers
            |> std.kernel.slot.names
            |> std.List.filter std.kernel.slot.isDefined
            |> std.throwIf (
              std.List.isEmpty path && (layers |> std.kernel.slot.names |> std.List.contains "self")
            ) "std.kernel: root cannot define a slot named 'self' (reserved for object receiver)";

          allSlotNames = definedSlotNames |> std.List.filter std.kernel.slot.isRegular;

          definitionsBySlot =
            definedSlotNames |> std.Attrs.fromKeys (name: layers |> std.kernel.slot.definitions name);

          classifiedBySlot =
            definedSlotNames
            |> std.Attrs.fromKeys (name: std.kernel.definition.classifyObject definitionsBySlot.${name});

          slots =
            definedSlotNames
            |> std.Attrs.fromKeys (
              slotName:
              let
                slotPath = path ++ [ slotName ];
                slotDefinitions = definitionsBySlot.${slotName};
              in
              classifiedBySlot.${slotName}
              |> std.Option.mapOr (std.kernel.definition.resolve slotPath slotDefinitions) (
                { objectDefinitions, resends }:
                let
                  childObject = std.kernel.runtime.evaluateObject {
                    inherit root;
                    path = slotPath;
                    definitions = objectDefinitions;
                  };
                in
                if std.List.isEmpty resends then
                  childObject
                else
                  let
                    minObject =
                      objectDefinitions |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                    baseNode = {
                      inherit (minObject) parentDepth source;
                      metadata = std.List.empty;
                      body = std.kernel.definition.body.atom childObject;
                    };
                  in
                  std.kernel.definition.resolve slotPath ([ baseNode ] ++ resends)
              )
            );

          parentViews =
            collected.resolvedParents
            |> std.Attrs.map (
              resolved:
              std.kernel.runtime.instantiate {
                inherit path root self;
                identity =
                  unsealMirror resolved.target |> std.Option.mapOr { __id = _: null; } ({ identity, ... }: identity);
                definitions = std.kernel.definition.ofParent resolved;
              }
            );

          ownDepth =
            collected.expanded
            |> std.List.map ({ parentDepth, ... }: parentDepth)
            |> std.List.min
            |> std.Option.unwrapOr 0;

          evaluateMetadata =
            metadataPath: metadataDefinitions:
            std.kernel.runtime.evaluateObject {
              inherit root;
              path = metadataPath;
              definitions = metadataDefinitions;
            };

          regularSlotInfo =
            slotName:
            let
              rawDefinitions = definitionsBySlot.${slotName};
              hasDefinitions =
                org.nixos.nix.eval.try (std.List.length rawDefinitions)
                |> std.Option.mapOr false (std.Function.const true);
              entries =
                hasDefinitions
                |> std.Bool.branch rawDefinitions (
                  layers
                  |> std.List.filter (
                    entry: entry.body.kind == "attrs" && (entry.body.value |> std.Attrs.containsKey slotName)
                  )
                );
              sourcesOf = list: list |> std.List.filterMap ({ source, ... }: source) |> std.List.unique;
              provenance =
                if std.List.isEmpty entries then
                  { }
                else
                  let
                    shallow = std.kernel.definition.splitShallowest entries;
                  in
                  if shallow.minLayer.parentDepth > ownDepth then
                    { inherited = sourcesOf shallow.top; }
                  else if std.List.isEmpty shallow.rest then
                    { }
                  else
                    let
                      next = std.kernel.definition.splitShallowest shallow.rest;
                      from = sourcesOf next.top;
                    in
                    if hasDefinitions && (shallow.top |> std.List.any std.kernel.definition.isResend) then
                      { resent = from; }
                    else
                      { overrides = from; };
              isChild =
                hasDefinitions
                && (
                  classifiedBySlot.${slotName}
                  |> std.Option.mapOr false (
                    { resends, ... }:
                    std.List.isEmpty resends
                    || (org.nixos.nix.eval.try slots.${slotName} |> std.Option.mapOr false std.kernel.isObject)
                  )
                );
              # Leaf-slot metadata only; child objects carry their own metadata on `child.__mirror`.
              metadataDefinitions =
                if hasDefinitions && !isChild then
                  rawDefinitions |> std.kernel.definition.collectMetadata
                else
                  std.List.empty;
            in
            provenance
            // (isChild |> std.Bool.thenAttrs { child = true; })
            // (
              (!std.List.isEmpty metadataDefinitions)
              |> std.Bool.thenAttrs {
                metadata = evaluateMetadata (
                  path
                  ++ [
                    slotName
                    "__metadata"
                  ]
                ) metadataDefinitions;
              }
            );

          parentSlotInfo =
            slotName: resolved:
            let
              targetPath =
                unsealMirror resolved.target
                |> std.Option.flatMap (
                  { path, ... }: (!std.List.isEmpty path) |> std.Bool.thenSome (std.kernel.slot.renderPath path)
                );
              metadataDefinitions =
                collected.expanded |> std.kernel.slot.definitions slotName |> std.kernel.definition.collectMetadata;
            in
            (
              targetPath
              |> std.Option.mapOr { } (target: {
                inherit target;
              })
            )
            // (
              (!std.List.isEmpty metadataDefinitions)
              |> std.Bool.thenAttrs {
                metadata = evaluateMetadata (
                  path
                  ++ [
                    slotName
                    "__metadata"
                  ]
                ) metadataDefinitions;
              }
            );

          mirror = {
            inherit identity path;
            definitions = boundDefinitions;
            metadata = evaluateMetadata (path ++ [ "__metadata" ]) (
              std.kernel.definition.collectMetadata collected.expanded
            );
            slots =
              (allSlotNames |> std.Attrs.fromKeys regularSlotInfo)
              // (collected.resolvedParents |> std.Attrs.imap parentSlotInfo);
          };
        in
        slots // parentViews // { __mirror = mirrorSeal.seal mirror; };

      evaluateObject =
        {
          definitions,
          path ? std.List.empty,
          root ? std.Option.None,
        }:
        let
          identity = {
            __id = _: null;
          };
        in
        std.Function.fix (
          self:
          std.kernel.runtime.instantiate {
            inherit
              definitions
              identity
              path
              self
              ;
            root = if std.List.isEmpty path then std.Option.Some self else root;
          }
        );
    };

    mirrorOf =
      value:
      unsealMirror value
      |> std.Option.map (mirror: {
        inherit (mirror) metadata slots;
      });

    mirrorOf' =
      value: std.kernel.mirrorOf value |> std.Option.expect' "std.kernel.mirrorOf': expected an object";

    evaluate =
      definition:
      std.kernel.runtime.evaluateObject {
        definitions = definition |> std.kernel.definition.flatten { };
      };
  };
}
