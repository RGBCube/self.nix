{ std, ... }:
{
  std.kernel = {
    tag.types = {
      object = "_object";
      resend = "_resend";
      merge = "_merge";
      boundary = "_boundary";
      order = "_order";
      meta = "_meta";
    };

    tag.mark = value: value // { _self = true; };
    tag.isTagged = std.Attrs.containsKey "_self";
    tag.wrap = type: value: std.kernel.tag.mark <| { ${type} = value; };

    tag.unwrap =
      type: value:
      value.${type}
      |> std.kernel.throwIf (!std.kernel.tag.isTagged value) "tag.unwrap: expected tagged value";

    tag.has = type: value: std.kernel.tag.isTagged value && (value |> std.Attrs.containsKey type);

    tag.get =
      type: value:
      (value |> std.kernel.tag.has type) |> std.Bool.thenSome (value |> std.kernel.tag.unwrap type);

    throwIf =
      cond: msg: value:
      if cond then throw msg else value;

    isEvaluated = std.Attrs.containsKey "__mirror__";
    isAtomic = value: std.boundary.implicit |> std.Attrs.values |> std.List.any (pred: pred value);

    keysOf =
      value:
      if std.kernel.isEvaluated value then (std.reflect value).slots.all else value |> std.Attrs.keys;

    renderPath = path: "." + (path |> std.String.join ".");

    slot.isParent = std.String.endsWith "-";
    slot.isMirror = std.cmp.eq "__mirror__";
    slot.isDunder = std.String.startsWith "__";
    slot.isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isDunder name;
    slot.isDefined = name: !std.kernel.slot.isParent name && !std.kernel.slot.isMirror name;

    slot.parentPriority =
      name:
      name
      |> std.String.stripEnd "-"
      |> std.Option.match {
        None = std.Function.const 0;
        Some = rest: 1 + std.kernel.slot.parentPriority rest;
      };

    slot.names =
      layers:
      layers
      |> std.List.filterMap (
        { body, ... }:
        body
        |> std.kernel.def.Body.matchOr (std.Function.const std.Option.None) {
          Attrs = attrs: std.Option.Some (attrs |> std.Attrs.keys);
        }
      )
      |> std.List.flatten
      |> std.List.unique;

    slot.defs =
      slotName: layers:
      layers
      |> std.List.filterMap (
        entry:
        entry.body
        |> std.kernel.def.Body.matchOr (std.Function.const std.Option.None) {
          Attrs =
            attrs:
            attrs
            |> std.Attrs.get slotName
            |> std.Option.map (
              std.kernel.def.flatten {
                inherit (entry) depth order parentPriority;
              }
            );
        }
      )
      |> std.List.flatten;

    def.Body =
      let
        Attrs = std.Value.Data "std.kernel.def.Body.Attrs" std.Any;
        Object = std.Value.Data "std.kernel.def.Body.Object" std.Any;
        Resend = std.Value.Data "std.kernel.def.Body.Resend" std.Any;
        Value = std.Value.Data "std.kernel.def.Body.Value" std.Any;
        Boundary = std.Value.Data "std.kernel.def.Body.Boundary" std.Any;
      in
      std.Value.Variant {
        inherit
          Attrs
          Object
          Resend
          Value
          Boundary
          ;
      }
      // {
        inherit
          Attrs
          Object
          Resend
          Value
          Boundary
          ;
      };

    def.isObject =
      { body, ... }:
      (body |> std.Value.lte std.kernel.def.Body.Attrs)
      || (body |> std.Value.lte std.kernel.def.Body.Object);

    def.isConstraint =
      { body, ... }:
      body
      |> std.kernel.def.Body.matchOr (std.Function.const false) {
        Value = std.Value.isLattice;
        Attrs = std.Value.isLattice;
      };

    def.extractConstraint =
      { body, ... }:
      body
      |> std.kernel.def.Body.match {
        Value = std.Function.id;
        Attrs = std.Function.id;
        Boundary = std.Function.const (throw "unreachable");
        Resend = std.Function.const (throw "unreachable");
        Object = std.Function.const (throw "unreachable");
      };

    def.checkConstraints =
      path: constraints: value:
      constraints
      |> std.List.fold value (
        v: constraint:
        v
        |> std.Value.validate constraint
        |> std.Result.match {
          Ok = std.Function.id;
          Err = err: throw "slot ${std.kernel.renderPath path}: ${std.Value.formatError err}";
        }
      );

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
      xs:
      let
        split = xs |> std.List.partition std.kernel.def.isConstraint;
      in
      !std.List.isEmpty split.rest && (split.rest |> std.List.all std.kernel.def.isObject);

    def.collectMeta = defs: defs |> std.List.flatMap ({ meta, ... }: meta);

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

    def.attachMeta =
      extraMeta: entries:
      if std.List.isEmpty extraMeta || std.List.isEmpty entries then
        entries
      else
        let
          first = builtins.head entries;
          rest = std.List.generate (i: builtins.elemAt entries (i + 1)) (std.List.length entries - 1);
        in
        [ (first // { meta = extraMeta ++ first.meta; }) ] ++ rest;

    def.flatten =
      {
        depth ? 0,
        parentPriority ? 0,
        order ? std.kernel.def.emptyOrder,
        meta ? std.List.empty,
      }:
      value:
      if !std.kernel.tag.isTagged value then
        [
          {
            inherit
              depth
              meta
              order
              parentPriority
              ;
            body =
              if builtins.isAttrs value && !std.kernel.isAtomic value then
                std.kernel.def.Body.Attrs value
              else
                std.kernel.def.Body.Value value;
          }
        ]
      else
        let
          ord =
            value
            |> std.kernel.tag.get std.kernel.tag.types.order
            |> std.Option.unwrapOr std.kernel.def.emptyOrder;
          addedMeta =
            value
            |> std.kernel.tag.get std.kernel.tag.types.meta
            |> std.Option.mapOr std.List.empty (
              std.kernel.def.flatten {
                inherit depth parentPriority;
              }
            );
          allMeta = meta ++ addedMeta;
          next = {
            inherit depth parentPriority;
            meta = std.List.empty;
            order = std.kernel.def.mergeOrder order ord;
          };
          entries =
            (
              value
              |> std.kernel.tag.get std.kernel.tag.types.merge
              |> std.Option.mapOr std.List.empty (
                { fst, snd }: (fst |> std.kernel.def.flatten next) ++ (snd |> std.kernel.def.flatten next)
              )
            )
            ++ (
              value
              |> std.kernel.tag.get std.kernel.tag.types.object
              |> std.Option.map (fn: next // { body = std.kernel.def.Body.Object fn; })
              |> std.Option.toList
            )
            ++ (
              value
              |> std.kernel.tag.get std.kernel.tag.types.resend
              |> std.Option.map (fn: next // { body = std.kernel.def.Body.Resend fn; })
              |> std.Option.toList
            )
            ++ (
              value
              |> std.kernel.tag.get std.kernel.tag.types.boundary
              |> std.Option.map (v: next // { body = std.kernel.def.Body.Boundary v; })
              |> std.Option.toList
            );
        in
        entries |> std.kernel.def.attachMeta allMeta;

    def.ofParent =
      resolved:
      if std.kernel.isEvaluated resolved.target then
        (std.reflect resolved.target).defs
      else
        resolved.target |> std.kernel.def.flatten { parentPriority = resolved.priority; };

    def.apply =
      path: acc: node:
      node.body
      |> std.kernel.def.Body.match {
        Resend =
          fn:
          acc
          |> std.Option.expect' "resend used on ${std.kernel.renderPath path} with no earlier definition"
          |> fn
          |> std.Option.Some;
        Value = std.Option.Some;
        Boundary = std.Option.Some;
        Attrs = std.Option.Some;
        Object = fn: std.Option.Some (std.object fn);
      };

    def.resolveWith =
      path: defs:
      if std.List.isEmpty defs then
        std.Option.None
      else
        let
          split = defs |> std.List.partition std.kernel.def.isConstraint;
          constraints = split.matched |> std.List.map std.kernel.def.extractConstraint;
          valueDefs = split.rest;
        in
        if std.List.isEmpty valueDefs then
          let
            unified =
              if std.List.length constraints == 1 then
                builtins.head constraints
              else
                constraints |> std.List.fold std.Any (acc: c: acc |> std.Value.meet c);
          in
          if std.List.length constraints > 1 && std.Value.isNever unified then
            throw "Incompatible constraints on ${std.kernel.renderPath path}: [${
              constraints |> std.List.map std.Value.describe |> std.String.join ", "
            }]"
          else
            std.Option.Some {
              value = unified;
              depth =
                split.matched
                |> std.List.map ({ depth, ... }: depth)
                |> std.List.min
                |> std.Option.unwrapOr 0;
            }
        else
          let
            explicitGraph = std.Dag.from {
              items = valueDefs |> std.List.map std.kernel.def.withLabels;
              hasEdge = std.kernel.def.explicitEdge;
            };
          in
          explicitGraph
          |> std.Dag.extendEdges (
            u: v: !(explicitGraph |> std.Dag.reaches v u) && std.kernel.def.implicitEdge u.value v.value
          )
          |> std.Dag.popSinks ({ body, ... }: body |> std.Value.lte std.kernel.def.Body.Resend)
          |> std.Result.match {
            Ok =
              chain:
              chain
              |> std.List.reverse
              |> std.List.fold std.Option.None (std.kernel.def.apply path)
              |> std.Option.map (value: {
                value = std.kernel.def.checkConstraints path constraints value;
                depth = chain |> std.List.head |> std.Option.mapOr 0 ({ depth, ... }: depth);
              });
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

    def.resolve =
      path: defs:
      std.kernel.def.resolveWith path defs |> std.Option.mapOr std.merge.empty ({ value, ... }: value);

    runtime.collectLayers =
      {
        baseStd,
        self,
        root,
        path,
      }:
      depth: inheritedParentPriority: defs:
      let
        scope =
          # HACK(root-scope-bootstrap, start): Nix's `//` forces `root` to WHNF, which would
          # infinite-recurse while computing `root`'s own spine (`path == [ ]`) or `baseStd`
          # (`root == None`), so we expose `{ std = baseStd; inherit self; }` instead of `root // { inherit self; }`.
          if std.List.isEmpty path then
            {
              std = baseStd;
              inherit self;
            }
          else
            root
            |> std.Option.mapOr {
              std = baseStd;
              inherit self;
            } (r: r // { inherit self; });
        # HACK(root-scope-bootstrap, end)

        shift =
          entry:
          entry
          // {
            depth = entry.depth + depth;
            parentPriority = if depth == 0 then entry.parentPriority else inheritedParentPriority;
          };

        expand = std.List.flatMap (
          entry:
          entry.body
          |> std.kernel.def.Body.matchOr (std.Function.const [ entry ]) {
            Object =
              fn:
              fn scope
              |> std.kernel.def.flatten {
                inherit (entry) depth order parentPriority;
              }
              |> expand
              |> std.kernel.def.attachMeta entry.meta;
          }
        );

        expanded = defs |> std.List.map shift |> expand;

        resolvedParents =
          expanded
          |> std.kernel.slot.names
          |> std.List.filter std.kernel.slot.isParent
          |> std.List.filterMap (
            slotName:
            expanded
            |> std.kernel.slot.defs slotName
            |> std.kernel.def.resolveWith (path ++ [ slotName ])
            |> std.Option.filter ({ value, ... }: value != null && value != std.Option.None)
            |> std.Option.map (resolved: {
              name = slotName;
              value = {
                priority = std.kernel.slot.parentPriority slotName;
                inherit (resolved) depth;
                target = resolved.value;
              };
            })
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
                  path
                  root
                  self
                  ;
              } (resolved.depth + 1) resolved.priority
            ).layers
          );
      in
      {
        inherit expanded resolvedParents;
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
          |> std.kernel.throwIf (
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
            if !std.kernel.slot.isDunder slotName && std.kernel.def.allDefinitions slotDefs then
              let
                split = slotDefs |> std.List.partition std.kernel.def.isConstraint;
                constraints = split.matched |> std.List.map std.kernel.def.extractConstraint;
                obj = std.kernel.runtime.evalObject {
                  inherit baseStd root;
                  parent = std.Option.Some self;
                  path = slotPath;
                  defs = split.rest;
                };
              in
              if std.List.isEmpty constraints then
                obj
              else
                std.kernel.def.checkConstraints slotPath constraints obj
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

        ownDepth =
          collected.expanded
          |> std.List.map ({ depth, ... }: depth)
          |> std.List.min
          |> std.Option.unwrapOr 0;

        evalMeta =
          metaPath: metaDefs:
          std.kernel.runtime.evalObject {
            inherit baseStd root;
            parent = std.Option.Some self;
            path = metaPath;
            defs = metaDefs;
          };

        mirror = {
          inherit
            baseStd
            defs
            parent
            path
            root
            ;
          meta = evalMeta (path ++ [ "__meta__" ]) (std.kernel.def.collectMeta collected.expanded);
          slots = {
            all = allSlotNames;
            own =
              collected.expanded
              |> std.List.filter ({ depth, ... }: depth == ownDepth)
              |> std.kernel.slot.names
              |> std.List.filter std.kernel.slot.isRegular;
            dunder = definedSlotNames |> std.List.filter std.kernel.slot.isDunder;
            meta =
              allSlotNames
              |> std.List.filterMap (
                slotName:
                let
                  metaDefs = layers |> std.kernel.slot.defs slotName |> std.kernel.def.collectMeta;
                in
                (!std.List.isEmpty metaDefs)
                |> std.Bool.thenSome {
                  name = slotName;
                  value = evalMeta (
                    path
                    ++ [
                      slotName
                      "__meta__"
                    ]
                  ) metaDefs;
                }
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
      {
        baseStd,
        defs,
        parent ? std.Option.None,
        path ? std.List.empty,
        root ? std.Option.None,
      }:
      std.Function.fix (
        self:
        std.kernel.runtime.instantiate {
          inherit
            baseStd
            defs
            parent
            path
            self
            ;
          root = if std.List.isEmpty path then std.Option.Some self else root;
        }
      );
  };

  std.boundary.implicit.evaluated = std.kernel.isEvaluated;
}
