# Pure Self 3.0 evaluator kernel, parameterized by `boot/prelude.nix`.
prelude:
prelude.fix (
  kernel:
  let
    mirrorKey = {
      __mirrorKey__ = _: null;
    };
    sealMirror =
      payload: candidate: if candidate == mirrorKey then payload else throw "std.kernel: sealed mirror";
    unsealMirror =
      caller: value:
      let
        raw = value.__mirror__ |> kernel.throwIf (!kernel.isObject value) "${caller}: expected an object";
      in
      raw mirrorKey;
    implicitAtoms = {
      evaluated = kernel.isObject;
      tag = prelude.Attrs.containsKey "__tag__";
      derivation = attrs: builtins.isAttrs attrs && (attrs ? type) && attrs.type == "derivation";
    };

    expandModule =
      root: entry:
      if entry.body.kind == "module" then
        let
          rootObject = root |> prelude.Option.unwrapOr { };
          args = builtins.functionArgs entry.body.fn;
          boundScope =
            args
            |> prelude.Attrs.keys
            |> prelude.List.filter (name: rootObject |> prelude.Attrs.containsKey name)
            |> prelude.Attrs.fromKeys (name: rootObject.${name});
        in
        entry.body.fn boundScope
        |> kernel.definition.flatten {
          inherit (entry) parentDepth metadata;
        }
      else
        [ entry ];
  in
  {
    expression = kind: fields: fields // { __self__ = kind; };
    isExpression = prelude.Attrs.containsKey "__self__";

    empty = kernel.expression "empty" { };

    object =
      fn:
      if (fn ? __self__) && fn.__self__ == "object" then
        fn
      else
        kernel.expression "object" { inherit fn; };

    module =
      fn:
      if (fn ? __self__) && fn.__self__ == "module" then
        fn
      else
        kernel.expression "module" { inherit fn; };

    merge =
      right: left:
      kernel.expression "merge" {
        fst = left;
        snd = right;
      };

    throwIf =
      cond: message: value:
      if cond then throw message else value;

    isObject = value: (value ? __mirror__) && builtins.isFunction value.__mirror__;
    inherit implicitAtoms;
    isAtom = value: implicitAtoms |> prelude.Attrs.values |> prelude.List.any (pred: pred value);

    renderPath = path: "." + (path |> prelude.String.join ".");

    slot = {
      isParent = prelude.String.endsWith "-";
      isDunder = prelude.String.startsWith "__";
      isRegular = name: !kernel.slot.isParent name && !kernel.slot.isDunder name;
      isDefined = name: !kernel.slot.isParent name && name != "__mirror__";

      names =
        layers:
        layers
        |> prelude.List.filterMap (
          { body, ... }:
          (body.kind == "attrs") |> prelude.Bool.thenSome (body.value |> prelude.Attrs.keys)
        )
        |> prelude.List.flatten
        |> prelude.List.unique;

      definitions =
        slotName: layers:
        layers
        |> prelude.List.filterMap (
          entry:
          if entry.body.kind == "attrs" then
            entry.body.value
            |> prelude.Attrs.get slotName
            |> prelude.Option.map (
              kernel.definition.flatten {
                inherit (entry) parentDepth;
              }
            )
          else
            prelude.Option.None
        )
        |> prelude.List.flatten;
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

      # Classifies a slot's definitions: if all non-resend definitions at the shallowest depth are objects,
      # returns `Some { objectDefinitions; resends; }` (shadowing any deeper non-object definitions).
      classifyObject =
        definitions:
        let
          split = definitions |> prelude.List.partition kernel.definition.isResend;
          resends = split.matched;
          nonResends = split.rest;
        in
        if prelude.List.isEmpty nonResends then
          prelude.Option.None
        else
          let
            minDepth = nonResends |> prelude.List.minBy kernel.definition.lessDepth |> prelude.Option.unwrap';
            shallowest = nonResends |> prelude.List.filter (kernel.definition.sameDepth minDepth);
          in
          if shallowest |> prelude.List.all kernel.definition.isObject then
            let
              nonObjects = nonResends |> prelude.List.filter (entry: !kernel.definition.isObject entry);
              objectDefinitions =
                if prelude.List.isEmpty nonObjects then
                  nonResends
                else
                  let
                    barrier = nonObjects |> prelude.List.minBy kernel.definition.lessDepth |> prelude.Option.unwrap';
                  in
                  nonResends
                  |> prelude.List.filter (
                    entry: kernel.definition.isObject entry && kernel.definition.lessDepth entry barrier
                  );
            in
            prelude.Option.Some { inherit objectDefinitions resends; }
          else
            prelude.Option.None;

      collectMetadata = definitions: definitions |> prelude.List.flatMap ({ metadata, ... }: metadata);

      lessDepth = left: right: left.parentDepth < right.parentDepth;
      sameDepth = left: right: left.parentDepth == right.parentDepth;

      attachMetadata =
        extraMetadata: entries:
        if prelude.List.isEmpty extraMetadata || prelude.List.isEmpty entries then
          entries
        else
          let
            first = prelude.List.head' entries;
            rest = prelude.List.tail' entries;
          in
          [ (first // { metadata = extraMetadata ++ first.metadata; }) ] ++ rest;

      flatten =
        {
          parentDepth ? 0,
          metadata ? prelude.List.empty,
        }:
        value:
        let
          entry = body: {
            inherit
              parentDepth
              metadata
              body
              ;
          };
        in
        if !kernel.isExpression value then
          [
            (entry (
              if builtins.isAttrs value && !kernel.isAtom value then
                kernel.definition.body.attrs value
              else
                kernel.definition.body.atom value
            ))
          ]
        else
          prelude.Attrs.get value.__self__ {
            empty = prelude.List.empty;
            object = [ (entry (kernel.definition.body.object value.fn)) ];
            module = [ (entry (kernel.definition.body.module value.fn)) ];
            resend = [ (entry (kernel.definition.body.resend value.fn)) ];
            atom =
              let
                unwrap =
                  inner: if (inner ? __self__) && inner.__self__ == "atom" then unwrap inner.value else inner;
              in
              [ (entry (kernel.definition.body.atom (unwrap value.value))) ];
            merge =
              let
                next = {
                  inherit parentDepth;
                };
              in
              ((value.fst |> kernel.definition.flatten next) ++ (value.snd |> kernel.definition.flatten next))
              |> kernel.definition.attachMetadata metadata;
            metadata =
              let
                addedMetadata = value.metadata |> kernel.definition.flatten { inherit parentDepth; };
              in
              value.value
              |> kernel.definition.flatten {
                inherit parentDepth;
                metadata = metadata ++ addedMetadata;
              };
          }
          |> prelude.Option.expect' "std.kernel.definition.flatten: unknown __self__ kind '${toString value.__self__}'";

      ofParent =
        resolved:
        if kernel.isObject resolved.target then
          (unsealMirror "std.kernel" resolved.target).definitions
        else
          resolved.target |> kernel.definition.flatten { };

      resolveWith =
        path: definitions:
        let
          step =
            remaining:
            if prelude.List.isEmpty remaining then
              prelude.Option.None
            else
              let
                minLayer = remaining |> prelude.List.minBy kernel.definition.lessDepth |> prelude.Option.unwrap';
                top = remaining |> prelude.List.filter (kernel.definition.sameDepth minLayer);
                rest = remaining |> prelude.List.filter (entry: !kernel.definition.sameDepth minLayer entry);
              in
              if prelude.List.length top > 1 then
                throw (
                  "std.kernel: ambiguous slot ${kernel.renderPath path}: ${toString (prelude.List.length top)} definitions "
                  + "at depth ${toString minLayer.parentDepth}; "
                  + "disambiguate by overriding on the child"
                )
              else
                let
                  winner = prelude.List.head' top;
                in
                if winner.body.kind == "resend" then
                  step rest
                  |> prelude.Option.expect' "std.kernel: resend used on ${kernel.renderPath path} with no earlier definition"
                  |> (
                    { value, ... }:
                    prelude.Option.Some {
                      value = winner.body.fn value;
                      inherit (winner) parentDepth;
                    }
                  )
                else
                  prelude.Option.Some {
                    value =
                      if winner.body.kind == "object" then
                        kernel.object winner.body.fn
                      else if winner.body.kind == "module" then
                        kernel.module winner.body.fn
                      else
                        winner.body.value;
                    inherit (winner) parentDepth;
                  };
        in
        step definitions;

      resolve =
        path: definitions:
        kernel.definition.resolveWith path definitions
        |> prelude.Option.mapOr kernel.empty ({ value, ... }: value);
    };

    runtime = {
      collectLayers =
        {
          self,
          root,
          path,
        }:
        definitions:
        let
          expand = prelude.List.flatMap (
            entry:
            if entry.body.kind == "module" then
              expandModule root entry |> expand
            else if entry.body.kind == "object" then
              entry.body.fn self
              |> kernel.definition.flatten {
                inherit (entry) parentDepth;
              }
              |> expand
              |> kernel.definition.attachMetadata entry.metadata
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
                |> kernel.slot.names
                |> prelude.List.filter kernel.slot.isParent
                |> prelude.List.filterMap (
                  slotName:
                  expanded
                  |> kernel.slot.definitions slotName
                  |> kernel.definition.resolveWith (path ++ [ slotName ])
                  |> prelude.Option.map (resolved: {
                    name = slotName;
                    value = {
                      inherit (resolved) parentDepth;
                      target = resolved.value;
                    };
                  })
                )
                |> prelude.Attrs.fromEntries;

              parentNodes =
                resolvedParents
                |> prelude.Attrs.values
                |> prelude.List.flatMap (
                  resolved:
                  let
                    childParentDepth = baseParentDepth + resolved.parentDepth + 1;
                    childIdentity =
                      if kernel.isObject resolved.target then
                        prelude.Option.Some (unsealMirror "std.kernel" resolved.target).identity
                      else
                        prelude.Option.None;
                    subtree = collectTree childParentDepth (kernel.definition.ofParent resolved);
                  in
                  [
                    {
                      identity = childIdentity;
                      parentDepth = childParentDepth;
                      entries = subtree.expanded;
                    }
                  ]
                  ++ subtree.parentNodes
                );
            in
            {
              inherit expanded resolvedParents parentNodes;
            };

          deduplicateParents = prelude.List.fold prelude.List.empty (
            acc: node:
            if node.identity == prelude.Option.None then
              acc ++ [ node ]
            else if acc |> prelude.List.any (existing: existing.identity == node.identity) then
              acc
              |> prelude.List.map (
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
            |> prelude.List.flatMap (
              node:
              node.entries
              |> prelude.List.map (
                entry:
                entry
                // {
                  parentDepth = entry.parentDepth + node.parentDepth;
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
          boundDefinitions = definitions |> prelude.List.flatMap (expandModule root);
          collected = boundDefinitions |> kernel.runtime.collectLayers { inherit path root self; };
          inherit (collected) layers;

          definedSlotNames =
            layers
            |> kernel.slot.names
            |> prelude.List.filter kernel.slot.isDefined
            |> kernel.throwIf (
              prelude.List.isEmpty path && (layers |> kernel.slot.names |> prelude.List.contains "self")
            ) "std.kernel: root cannot define a slot named 'self' (reserved for object receiver)";

          allSlotNames = definedSlotNames |> prelude.List.filter kernel.slot.isRegular;

          definitionsBySlot =
            definedSlotNames |> prelude.Attrs.fromKeys (name: layers |> kernel.slot.definitions name);

          classifiedBySlot =
            allSlotNames
            |> prelude.Attrs.fromKeys (name: kernel.definition.classifyObject definitionsBySlot.${name});

          slots =
            definedSlotNames
            |> prelude.Attrs.fromKeys (
              slotName:
              let
                slotPath = path ++ [ slotName ];
                slotDefinitions = definitionsBySlot.${slotName};
              in
              if !kernel.slot.isDunder slotName then
                classifiedBySlot.${slotName}
                |> prelude.Option.mapOr (kernel.definition.resolve slotPath slotDefinitions) (
                  { objectDefinitions, resends }:
                  let
                    childObject = kernel.runtime.evaluateObject {
                      inherit root;
                      path = slotPath;
                      definitions = objectDefinitions;
                    };
                  in
                  if prelude.List.isEmpty resends then
                    childObject
                  else
                    let
                      minObject =
                        objectDefinitions |> prelude.List.minBy kernel.definition.lessDepth |> prelude.Option.unwrap';
                      baseNode = {
                        inherit (minObject) parentDepth;
                        metadata = prelude.List.empty;
                        body = kernel.definition.body.atom childObject;
                      };
                    in
                    kernel.definition.resolve slotPath ([ baseNode ] ++ resends)
                )
              else
                kernel.definition.resolve slotPath slotDefinitions
            );

          isChildSlot =
            name:
            classifiedBySlot.${name}
            |> prelude.Option.mapOr false (
              { resends, ... }: prelude.List.isEmpty resends || kernel.isObject slots.${name}
            );

          parentViews =
            collected.resolvedParents
            |> prelude.Attrs.map (
              resolved:
              kernel.runtime.instantiate {
                inherit path root self;
                identity =
                  if kernel.isObject resolved.target then
                    (unsealMirror "std.kernel" resolved.target).identity
                  else
                    { __id__ = _: null; };
                definitions = kernel.definition.ofParent resolved;
              }
            );

          ownDepth =
            collected.expanded
            |> prelude.List.map ({ parentDepth, ... }: parentDepth)
            |> prelude.List.min
            |> prelude.Option.unwrapOr 0;

          evaluateMetadata =
            metadataPath: metadataDefinitions:
            kernel.runtime.evaluateObject {
              inherit root;
              path = metadataPath;
              definitions = metadataDefinitions;
            };

          mirror = {
            inherit identity;
            definitions = boundDefinitions;
            metadata = evaluateMetadata (path ++ [ "__metadata__" ]) (
              kernel.definition.collectMetadata collected.expanded
            );
            slots = {
              all = allSlotNames;
              own =
                collected.expanded
                |> prelude.List.filter ({ parentDepth, ... }: parentDepth == ownDepth)
                |> kernel.slot.names
                |> prelude.List.filter kernel.slot.isRegular;
              dunder = definedSlotNames |> prelude.List.filter kernel.slot.isDunder;
              # Leaf-slot metadata only; child objects carry their own metadata on `child.__mirror__`.
              metadata =
                allSlotNames
                |> prelude.List.filter (name: !isChildSlot name)
                |> prelude.List.filterMap (
                  slotName:
                  let
                    metadataDefinitions = definitionsBySlot.${slotName} |> kernel.definition.collectMetadata;
                  in
                  (!prelude.List.isEmpty metadataDefinitions)
                  |> prelude.Bool.thenSome {
                    name = slotName;
                    value = evaluateMetadata (
                      path
                      ++ [
                        slotName
                        "__metadata__"
                      ]
                    ) metadataDefinitions;
                  }
                )
                |> prelude.Attrs.fromEntries;
              children =
                allSlotNames |> prelude.List.filter isChildSlot |> prelude.Attrs.fromKeys (name: slots.${name});
            };
          };
        in
        slots // parentViews // { __mirror__ = sealMirror mirror; };

      evaluateObject =
        {
          definitions,
          path ? prelude.List.empty,
          root ? prelude.Option.None,
        }:
        let
          identity = {
            __id__ = _: null;
          };
        in
        prelude.fix (
          self:
          kernel.runtime.instantiate {
            inherit
              definitions
              identity
              path
              self
              ;
            root = if prelude.List.isEmpty path then prelude.Option.Some self else root;
          }
        );
    };

    mirrorOf =
      value:
      let
        mirror = unsealMirror "std.mirrorOf" value;
      in
      builtins.seq mirror {
        inherit (mirror) metadata slots;
      };

    evaluate =
      definition:
      kernel.runtime.evaluateObject {
        definitions = definition |> kernel.definition.flatten { };
      };
  }
)
