# Pure Self 3.0 evaluator kernel, parameterized by `prelude` (`boot/prelude.nix`
# or Stage-1 `std`) and `primitives` (`boot/primitives.nix`).
prelude: primitives:
prelude.fix (kernel: {
  expression = kind: fields: fields // { __self__ = kind; };
  isExpression = prelude.Attrs.containsKey "__self__";

  throwIf =
    cond: message: value:
    if cond then throw message else value;

  isAtom =
    value:
    (
      if kernel.isExpression primitives.atom.implicit then
        primitives.atom.implicit.value
      else
        primitives.atom.implicit
    )
    |> prelude.Attrs.values
    |> prelude.List.any (pred: pred value);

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
              inherit (entry) parentDepth forkDepth;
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
      resend = fn: {
        kind = "resend";
        inherit fn;
      };
      atom = value: {
        kind = "atom";
        inherit value;
      };
    };

    isObject = { body, ... }: body.kind == "attrs" || body.kind == "object";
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

    lessDepth =
      left: right:
      left.parentDepth < right.parentDepth
      || (left.parentDepth == right.parentDepth && left.forkDepth < right.forkDepth);

    sameDepth = left: right: left.parentDepth == right.parentDepth && left.forkDepth == right.forkDepth;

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
        forkDepth ? 0,
        metadata ? prelude.List.empty,
      }:
      value:
      let
        entry = body: {
          inherit
            parentDepth
            forkDepth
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
          resend = [ (entry (kernel.definition.body.resend value.fn)) ];
          atom =
            let
              unwrap = inner: if (inner ? __self__) && inner.__self__ == "atom" then unwrap inner.value else inner;
            in
            [ (entry (kernel.definition.body.atom (unwrap value.value))) ];
          merge =
            let
              next = {
                inherit parentDepth forkDepth;
              };
            in
            ((value.fst |> kernel.definition.flatten next) ++ (value.snd |> kernel.definition.flatten next))
            |> kernel.definition.attachMetadata metadata;
          metadata =
            let
              addedMetadata = value.metadata |> kernel.definition.flatten { inherit parentDepth forkDepth; };
            in
            value.value
            |> kernel.definition.flatten {
              inherit parentDepth forkDepth;
              metadata = metadata ++ addedMetadata;
            };
        }
        |> prelude.Option.expect' "std.kernel.definition.flatten: unknown __self__ kind '${toString value.__self__}'";

    ofParent =
      resolved:
      if primitives.isObject resolved.target then
        resolved.target.__mirror__.definitions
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
                "Ambiguous slot ${kernel.renderPath path}: ${toString (prelude.List.length top)} definitions "
                + "at depth (${toString minLayer.parentDepth}, ${toString minLayer.forkDepth}); "
                + "disambiguate with std.fork or override on the child"
              )
            else
              let
                winner = prelude.List.head' top;
              in
              if winner.body.kind == "resend" then
                step rest
                |> prelude.Option.expect' "resend used on ${kernel.renderPath path} with no earlier definition"
                |> (
                  { value, ... }:
                  prelude.Option.Some {
                    value = winner.body.fn value;
                    inherit (winner) parentDepth forkDepth;
                  }
                )
              else
                prelude.Option.Some {
                  value =
                    if winner.body.kind == "object" then primitives.object winner.body.fn else winner.body.value;
                  inherit (winner) parentDepth forkDepth;
                };
      in
      step definitions;

    resolve =
      path: definitions:
      kernel.definition.resolveWith path definitions
      |> prelude.Option.mapOr primitives.merge.empty ({ value, ... }: value);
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
        scope =
          if prelude.List.isEmpty path then
            { inherit self; }
          else
            root |> prelude.Option.mapOr { inherit self; } (rootObject: rootObject // { inherit self; });

        expand = prelude.List.flatMap (
          entry:
          if entry.body.kind == "object" then
            entry.body.fn scope
            |> kernel.definition.flatten {
              inherit (entry) parentDepth forkDepth;
            }
            |> expand
            |> kernel.definition.attachMetadata entry.metadata
          else
            [ entry ]
        );

        # Self 3.0 diamond rule: walk the parent DAG and deduplicate visits to the same canonical
        # ancestor object, keeping its deepest (longest-path) topological depth so descendants
        # always override their ancestors.
        collectTree =
          baseParentDepth: baseForkDepth: currDefinitions:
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
                    inherit (resolved) parentDepth forkDepth;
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
                  childForkDepth = baseForkDepth + resolved.forkDepth;
                  childOrigin =
                    if primitives.isObject resolved.target then
                      resolved.target.__mirror__.origin
                    else
                      prelude.Option.None;
                  subtree = collectTree childParentDepth childForkDepth (kernel.definition.ofParent resolved);
                in
                [
                  {
                    origin = childOrigin;
                    parentDepth = childParentDepth;
                    forkDepth = childForkDepth;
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
          if node.origin == prelude.Option.None then
            acc ++ [ node ]
          else if acc |> prelude.List.any (existing: existing.origin == node.origin) then
            acc
            |> prelude.List.map (
              existing:
              if existing.origin == node.origin && kernel.definition.lessDepth existing node then
                node
              else
                existing
            )
          else
            acc ++ [ node ]
        );

        tree = collectTree 0 0 definitions;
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
                forkDepth = entry.forkDepth + node.forkDepth;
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
        parent,
        path,
        origin,
        definitions,
      }:
      let
        collected = definitions |> kernel.runtime.collectLayers { inherit path root self; };
        inherit (collected) layers;

        definedSlotNames =
          layers
          |> kernel.slot.names
          |> prelude.List.filter kernel.slot.isDefined
          |> kernel.throwIf (
            prelude.List.isEmpty path && (layers |> kernel.slot.names |> prelude.List.contains "self")
          ) "root cannot define a slot named 'self' (reserved for object receiver)";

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
                    parent = prelude.Option.Some self;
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
                      inherit (minObject) parentDepth forkDepth;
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
            { resends, ... }: prelude.List.isEmpty resends || primitives.isObject slots.${name}
          );

        parentViews =
          collected.resolvedParents
          |> prelude.Attrs.map (
            resolved:
            kernel.runtime.instantiate {
              inherit
                origin
                parent
                path
                root
                self
                ;
              definitions = kernel.definition.ofParent resolved;
            }
          );

        ownForkDepth =
          collected.expanded
          |> prelude.List.map ({ forkDepth, ... }: forkDepth)
          |> prelude.List.min
          |> prelude.Option.unwrapOr 0;

        evaluateMetadata =
          metadataPath: metadataDefinitions:
          kernel.runtime.evaluateObject {
            inherit root;
            parent = prelude.Option.Some self;
            path = metadataPath;
            definitions = metadataDefinitions;
          };

        mirror = {
          inherit
            definitions
            origin
            parent
            path
            root
            ;
          metadata = evaluateMetadata (path ++ [ "__metadata__" ]) (
            kernel.definition.collectMetadata collected.expanded
          );
          slots = {
            all = allSlotNames;
            own =
              collected.expanded
              |> prelude.List.filter ({ forkDepth, ... }: forkDepth == ownForkDepth)
              |> kernel.slot.names
              |> prelude.List.filter kernel.slot.isRegular;
            dunder = definedSlotNames |> prelude.List.filter kernel.slot.isDunder;
            # Leaf-slot metadata only; child objects carry their own metadata on `child.__mirror__.metadata`.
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
      slots // parentViews // { __mirror__ = mirror; };

    evaluateObject =
      {
        definitions,
        origin ? prelude.Option.Some path,
        parent ? prelude.Option.None,
        path ? prelude.List.empty,
        root ? prelude.Option.None,
      }:
      prelude.fix (
        self:
        kernel.runtime.instantiate {
          inherit
            definitions
            origin
            parent
            path
            self
            ;
          root = if prelude.List.isEmpty path then prelude.Option.Some self else root;
        }
      );
  };
})
