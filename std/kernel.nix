{ std, ... }:
{
  std.kernel =
    std.doc ''
      Self evaluator internals (`tag`, `slot`, `def`, `runtime`, and value predicates).
    ''
    <| {
      tag.types = {
        object = "_object";
        resend = "_resend";
        merge = "_merge";
        raw = "_raw";
        order = "_order";
        doc = "_doc";
      };

      tag.mark = value: value // { _self = true; };
      tag.isTagged = std.Attrs.containsKey "_self";
      tag.instance = type: value: std.kernel.tag.mark <| { ${type} = value; };

      tag.uninstance =
        type: value:
        value.${type}
        |> std.trivial.throwIf (!std.kernel.tag.isTagged value) "tag.uninstance: expected tagged value";

      tag.isInstance =
        type: value: std.kernel.tag.isTagged value && (value |> std.Attrs.containsKey type);

      tag.get =
        type: value:
        (value |> std.kernel.tag.isInstance type)
        |> std.Bool.thenSome (value |> std.kernel.tag.uninstance type);

      isEvaluated = std.Attrs.containsKey "__mirror__";
      autoRaw =
        std.doc ''
          Extensible predicates for attrset values treated as atomic (auto-raw) rather than open Self objects.
          Modules register their own predicates here (e.g. `std/attrs.nix` registers `derivation`, `std/type.nix` registers `adt`).
        ''
        <| {
          evaluated = std.kernel.isEvaluated;
        };
      isAtomic = value: std.kernel.autoRaw |> std.Attrs.values |> std.List.any (pred: pred value);

      isDefinition =
        value:
        builtins.isAttrs value
        && !std.kernel.isAtomic value
        && (
          std.kernel.tag.isTagged value -> (value |> std.kernel.tag.isInstance std.kernel.tag.types.object)
        );

      keysOf =
        value:
        if std.kernel.isEvaluated value then (std.reflect value).slots.all else value |> std.Attrs.keys;

      renderPath = path: "." + (path |> std.String.join ".");

      slot.isParent = std.String.endsWith "-";
      slot.isMirror = std.cmp.eq "__mirror__";
      slot.isMeta = std.String.startsWith "__";
      slot.isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isMeta name;
      slot.isDefined = name: !std.kernel.slot.isParent name && !std.kernel.slot.isMirror name;

      slot.parentPriority =
        name:
        name
        |> std.String.stripEnd "-"
        |> std.Option.match {
          None = std.trivial.const 0;
          Some = rest: 1 + std.kernel.slot.parentPriority rest;
        };

      slot.names =
        layers:
        layers
        |> std.List.filterMap (
          { value, ... }: builtins.isAttrs value |> std.Bool.thenSome (value |> std.Attrs.keys)
        )
        |> std.List.flatten
        |> std.List.unique;

      slot.defs =
        slotName: layers:
        layers
        |> std.List.filterMap (
          entry:
          entry.value
          |> std.Attrs.get slotName
          |> std.Option.map (
            std.kernel.def.discharge {
              inherit (entry) depth order parentPriority;
            }
          )
        )
        |> std.List.flatten;

      def.emptyOrder = {
        labels = std.List.empty;
        before = std.List.empty;
        after = std.List.empty;
      };

      def.mergeOrder =
        a: b:
        let
          mergeField =
            field:
            (a |> std.Attrs.get field |> std.Option.unwrapOr std.List.empty)
            ++ (b |> std.Attrs.get field |> std.Option.unwrapOr std.List.empty)
            |> std.List.unique;
        in
        {
          labels = mergeField "labels";
          before = mergeField "before";
          after = mergeField "after";
        };

      def.allDefinitions =
        xs: !std.List.isEmpty xs && (xs |> std.List.all ({ value, ... }: std.kernel.isDefinition value));

      def.resolveDoc =
        defs:
        defs
        |> std.List.filter ({ doc, ... }: doc |> std.Type.memberOf std.Option.Some)
        |> std.List.sortBy (
          a: b: a.depth < b.depth || (a.depth == b.depth && a.parentPriority < b.parentPriority)
        )
        |> std.List.head
        |> std.Option.flatMap ({ doc, ... }: doc);

      def.describe =
        node:
        "${
          if !std.List.isEmpty node.order.labels then node.order.labels |> std.String.join "/" else "<anon>"
        } (depth=${toString node.depth}, dashes=${toString node.parentPriority})";

      def.formatNodes = xs: xs |> std.List.map std.kernel.def.describe |> std.String.join ", ";

      def.withLabels =
        entry:
        let
          o = entry.order;
        in
        entry
        // {
          allLabels =
            o.labels
            ++ (
              (!(o.before |> std.List.contains "normal") && !(o.after |> std.List.contains "normal"))
              |> std.Bool.thenList "normal"
            )
            |> std.List.unique;
        };

      def.explicitEdge =
        u: v:
        (u.order.before |> std.List.intersects v.allLabels)
        || (v.order.after |> std.List.intersects u.allLabels)
        || (u.order.before |> std.List.intersects v.order.after);

      def.implicitEdge =
        u: v: u.depth > v.depth || (u.depth == v.depth && u.parentPriority > v.parentPriority);

      def.discharge =
        {
          depth ? 0,
          parentPriority ? 0,
          order ? std.kernel.def.emptyOrder,
          doc ? std.Option.None,
        }:
        value:
        if !std.kernel.tag.isTagged value then
          [
            {
              inherit
                depth
                doc
                order
                parentPriority
                value
                ;
            }
          ]
        else
          let
            ord =
              value
              |> std.kernel.tag.get std.kernel.tag.types.order
              |> std.Option.unwrapOr std.kernel.def.emptyOrder;
            nextDoc = value |> std.kernel.tag.get std.kernel.tag.types.doc |> std.Option.or doc;
            next = {
              inherit depth parentPriority;
              doc = nextDoc;
              order = std.kernel.def.mergeOrder order ord;
            };
          in
          (
            value
            |> std.kernel.tag.get std.kernel.tag.types.merge
            |> std.Option.mapOr std.List.empty (std.List.flatMap (std.kernel.def.discharge next))
          )
          ++ (
            value
            |> std.kernel.tag.get std.kernel.tag.types.object
            |> std.Option.map (fn: next // { value = std.object fn; })
            |> std.Option.toList
          )
          ++ (
            value
            |> std.kernel.tag.get std.kernel.tag.types.resend
            |> std.Option.map (fn: next // { value = std.resend fn; })
            |> std.Option.toList
          )
          ++ (
            value
            |> std.kernel.tag.get std.kernel.tag.types.raw
            |> std.Option.map (v: next // { value = std.raw v; })
            |> std.Option.toList
          );

      def.ofParent =
        resolved:
        if std.kernel.isEvaluated resolved.target then
          (std.reflect resolved.target).defs
        else
          resolved.target |> std.kernel.def.discharge { parentPriority = resolved.priority; };

      def.apply =
        path: acc: node:
        node.value
        |> std.kernel.tag.get std.kernel.tag.types.resend
        |> std.Option.match {
          Some =
            fn:
            acc
            |> std.Option.expect' "resend used on ${std.kernel.renderPath path} with no earlier definition"
            |> fn
            |> std.Option.Some;
          None = std.trivial.const (
            node.value
            |> std.kernel.tag.get std.kernel.tag.types.raw
            |> std.Option.unwrapOr node.value
            |> std.Option.Some
          );
        };

      def.resolve =
        path: defs:
        if std.List.isEmpty defs then
          std.merge std.List.empty
        else
          let
            explicitGraph = std.Dag.from {
              items = defs |> std.List.map std.kernel.def.withLabels;
              hasEdge = std.kernel.def.explicitEdge;
            };
          in
          explicitGraph
          |> std.Dag.extendEdges (
            u: v: !(explicitGraph |> std.Dag.reaches v u) && std.kernel.def.implicitEdge u.value v.value
          )
          |> std.Dag.popSinks (entry: entry.value |> std.kernel.tag.isInstance std.kernel.tag.types.resend)
          |> std.Result.match {
            Ok =
              chain:
              chain
              |> std.List.reverse
              |> std.List.fold std.Option.None (std.kernel.def.apply path)
              |> std.Option.unwrapOr (std.merge std.List.empty);
            Err = std.Dag.Error.match {
              Cycle =
                items:
                throw "Cyclic ordering on ${std.kernel.renderPath path} involving [${std.kernel.def.formatNodes items}]";
              Ambiguous =
                items:
                throw (
                  "Ambiguous slot ${std.kernel.renderPath path}: no ordering between [${std.kernel.def.formatNodes items}]; "
                  + "disambiguate with order, trailing `-`s, or override on the child"
                );
            };
          };

      runtime.collectLayers =
        {
          baseStd,
          self,
          root,
          parent,
          path,
        }:
        depth: inheritedParentPriority: defs:
        let
          scope =
            # HACK(root-scope-bootstrap, start): Nix's `//` forces `root` to WHNF, which would
            # infinite-recurse while computing `root`'s own spine (`path == [ ]`) or `baseStd`
            # (`root == null`), so we expose `{ std = baseStd; inherit self; }` instead of `root // { inherit self; }`.
            if std.List.isEmpty path || root == null then
              {
                std = baseStd;
                inherit self;
              }
            else
              # HACK(root-scope-bootstrap, end)
              root // { inherit self; };

          shift =
            entry:
            entry
            // {
              depth = entry.depth + depth;
              parentPriority = if depth == 0 then entry.parentPriority else inheritedParentPriority;
            };

          expand = std.List.flatMap (
            entry:
            entry.value
            |> std.kernel.tag.get std.kernel.tag.types.object
            |> std.Option.match {
              Some =
                fn:
                fn scope
                |> std.kernel.def.discharge {
                  inherit (entry) depth order parentPriority;
                }
                |> expand;
              None = std.trivial.const [ entry ];
            }
          );

          expanded = defs |> std.List.map shift |> expand;

          resolvedParents =
            expanded
            |> std.kernel.slot.names
            |> std.List.filter std.kernel.slot.isParent
            |> std.List.filterMap (
              slotName:
              let
                winner = expanded |> std.kernel.slot.defs slotName |> std.kernel.def.resolve (path ++ [ slotName ]);
              in
              (winner != std.merge std.List.empty && winner != null)
              |> std.Bool.thenSome {
                name = slotName;
                value = {
                  priority = std.kernel.slot.parentPriority slotName;
                  target = winner;
                };
              }
            )
            |> std.Attrs.fromEntries;

          parentLayers =
            resolvedParents
            |> std.Attrs.values
            |> std.List.flatMap (
              resolved:
              (
                resolved
                |> std.kernel.def.ofParent
                |> std.kernel.runtime.collectLayers {
                  inherit
                    baseStd
                    parent
                    path
                    root
                    self
                    ;
                } (depth + 1) resolved.priority
              ).layers
            );
        in
        {
          inherit resolvedParents;
          layers = expanded ++ parentLayers;
        };

      runtime.instantiate =
        {
          baseStd,
          self,
          root,
          parent,
          path,
          defs,
        }:
        let
          collected =
            defs
            |> std.kernel.runtime.collectLayers {
              inherit
                baseStd
                parent
                path
                root
                self
                ;
            } 0 0;
          inherit (collected) layers;

          definedSlotNames =
            layers
            |> std.kernel.slot.names
            |> std.List.filter std.kernel.slot.isDefined
            |> std.trivial.throwIf (
              std.List.isEmpty path && (layers |> std.kernel.slot.names |> std.List.contains "self")
            ) "root cannot define a slot named 'self' (reserved for object receiver)";

          allSlotNames = definedSlotNames |> std.List.filter std.kernel.slot.isRegular;

          slots =
            definedSlotNames
            |> std.Attrs.fromKeys (
              slotName:
              let
                slotPath = path ++ [ slotName ];
                slotDefs = layers |> std.kernel.slot.defs slotName;
              in
              if std.kernel.def.allDefinitions slotDefs then
                std.kernel.runtime.evalObject {
                  inherit baseStd root;
                  parent = self;
                  path = slotPath;
                  defs = slotDefs;
                }
              else
                std.kernel.def.resolve slotPath slotDefs
            );

          parentViews =
            collected.resolvedParents
            |> std.Attrs.map (
              _: resolved:
              std.kernel.runtime.instantiate {
                inherit
                  baseStd
                  parent
                  path
                  root
                  self
                  ;
                defs = std.kernel.def.ofParent resolved;
              }
            );

          mirror = {
            inherit
              defs
              parent
              path
              root
              ;
            doc = std.kernel.def.resolveDoc defs;
            slots = {
              all = allSlotNames;
              own =
                layers
                |> std.List.filter ({ depth, ... }: depth == 0)
                |> std.kernel.slot.names
                |> std.List.filter std.kernel.slot.isRegular;
              meta = definedSlotNames |> std.List.filter std.kernel.slot.isMeta;
              docs =
                allSlotNames
                |> std.List.filterMap (
                  slotName:
                  layers
                  |> std.kernel.slot.defs slotName
                  |> std.kernel.def.resolveDoc
                  |> std.Option.map (value: {
                    name = slotName;
                    inherit value;
                  })
                )
                |> std.Attrs.fromEntries;
              children =
                allSlotNames
                |> std.List.filter (name: layers |> std.kernel.slot.defs name |> std.kernel.def.allDefinitions)
                |> std.Attrs.fromKeys (slotName: slots.${slotName});
            };
          };
        in
        slots // parentViews // { __mirror__ = mirror; };

      runtime.evalObject =
        args: std.trivial.fix (self: args // { inherit self; } |> std.kernel.runtime.instantiate);
    };
}
