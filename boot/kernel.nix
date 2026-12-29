{ std, ... }:
{
  std.kernel = {
    tag.types = {
      object = "_object";
      resend = "_resend";
      merge = "_merge";
      boundary = "_boundary";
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
                inherit (entry) parentDepth forkDepth;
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

    def.isResend = { body, ... }: body |> std.Value.lte std.kernel.def.Body.Resend;

    def.allDefinitions =
      xs:
      let
        nonResends = xs |> std.List.filter (d: !std.kernel.def.isResend d);
      in
      !std.List.isEmpty nonResends && (nonResends |> std.List.all std.kernel.def.isObject);

    def.collectMeta = defs: defs |> std.List.flatMap ({ meta, ... }: meta);

    def.lessDepth =
      a: b: a.parentDepth < b.parentDepth || (a.parentDepth == b.parentDepth && a.forkDepth < b.forkDepth);

    def.sameDepth = a: b: a.parentDepth == b.parentDepth && a.forkDepth == b.forkDepth;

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
        parentDepth ? 0,
        forkDepth ? 0,
        meta ? std.List.empty,
      }:
      value:
      if !std.kernel.tag.isTagged value then
        [
          {
            inherit
              parentDepth
              forkDepth
              meta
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
          addedMeta =
            value
            |> std.kernel.tag.get std.kernel.tag.types.meta
            |> std.Option.mapOr std.List.empty (
              std.kernel.def.flatten {
                inherit parentDepth forkDepth;
              }
            );
          allMeta = meta ++ addedMeta;
          next = {
            inherit parentDepth forkDepth;
            meta = std.List.empty;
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
        resolved.target |> std.kernel.def.flatten { };

    def.resolveWith =
      path: defs:
      let
        step =
          remaining:
          if std.List.isEmpty remaining then
            std.Option.None
          else
            let
              minLayer = remaining |> std.List.minBy std.kernel.def.lessDepth |> std.Option.unwrap';
              top = remaining |> std.List.filter (std.kernel.def.sameDepth minLayer);
              rest = remaining |> std.List.filter (d: !std.kernel.def.sameDepth minLayer d);
            in
            if std.List.length top > 1 then
              throw (
                "Ambiguous slot ${std.kernel.renderPath path}: ${toString (std.List.length top)} definitions "
                + "at depth (${toString minLayer.parentDepth}, ${toString minLayer.forkDepth}); "
                + "disambiguate with std.fork or override on the child"
              )
            else
              let
                winner = builtins.head top;
              in
              winner.body
              |> std.kernel.def.Body.match {
                Resend =
                  fn:
                  step rest
                  |> std.Option.expect' "resend used on ${std.kernel.renderPath path} with no earlier definition"
                  |> (
                    { value, ... }:
                    std.Option.Some {
                      value = fn value;
                      inherit (winner) parentDepth forkDepth;
                    }
                  );
                Value =
                  value:
                  std.Option.Some {
                    inherit value;
                    inherit (winner) parentDepth forkDepth;
                  };
                Boundary =
                  value:
                  std.Option.Some {
                    inherit value;
                    inherit (winner) parentDepth forkDepth;
                  };
                Attrs =
                  value:
                  std.Option.Some {
                    inherit value;
                    inherit (winner) parentDepth forkDepth;
                  };
                Object =
                  fn:
                  std.Option.Some {
                    value = std.object fn;
                    inherit (winner) parentDepth forkDepth;
                  };
              };
      in
      step defs;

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
      defs:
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

        expand = std.List.flatMap (
          entry:
          entry.body
          |> std.kernel.def.Body.matchOr (std.Function.const [ entry ]) {
            Object =
              fn:
              fn scope
              |> std.kernel.def.flatten {
                inherit (entry) parentDepth forkDepth;
              }
              |> expand
              |> std.kernel.def.attachMeta entry.meta;
          }
        );

        # Self 3.0 diamond rule: walk the parent DAG and deduplicate visits to the same canonical
        # ancestor object, keeping its deepest (longest-path) topological depth so descendants
        # always override their ancestors.
        collectTree =
          baseParentDepth: baseForkDepth: curDefs:
          let
            expanded = curDefs |> expand;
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
                    inherit (resolved) parentDepth forkDepth;
                    target = resolved.value;
                  };
                })
              )
              |> std.Attrs.fromEntries;

            parentNodes =
              resolvedParents
              |> std.Attrs.values
              |> std.List.flatMap (
                resolved:
                let
                  childParentDepth = baseParentDepth + resolved.parentDepth + 1;
                  childForkDepth = baseForkDepth + resolved.forkDepth;
                  childOrigin =
                    if std.kernel.isEvaluated resolved.target then
                      (std.reflect resolved.target).origin
                    else
                      std.Option.None;
                  sub = collectTree childParentDepth childForkDepth (std.kernel.def.ofParent resolved);
                in
                [
                  {
                    origin = childOrigin;
                    parentDepth = childParentDepth;
                    forkDepth = childForkDepth;
                    entries = sub.expanded;
                  }
                ]
                ++ sub.parentNodes
              );
          in
          {
            inherit expanded resolvedParents parentNodes;
          };

        dedupParents = std.List.fold std.List.empty (
          acc: node:
          if node.origin == std.Option.None then
            acc ++ [ node ]
          else if acc |> std.List.any (existing: existing.origin == node.origin) then
            acc
            |> std.List.map (
              existing:
              if existing.origin == node.origin && std.kernel.def.lessDepth existing node then node else existing
            )
          else
            acc ++ [ node ]
        );

        tree = collectTree 0 0 defs;
        parentLayers =
          tree.parentNodes
          |> dedupParents
          |> std.List.flatMap (
            node:
            node.entries
            |> std.List.map (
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

    runtime.instantiate =
      {
        baseStd,
        self,
        root,
        parent,
        path,
        origin,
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
          };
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
                split = slotDefs |> std.List.partition std.kernel.def.isResend;
                resends = split.matched;
                objDefs = split.rest;
                obj = std.kernel.runtime.evalObject {
                  inherit baseStd root;
                  parent = std.Option.Some self;
                  path = slotPath;
                  defs = objDefs;
                };
              in
              if std.List.isEmpty resends then
                obj
              else
                let
                  minObj = objDefs |> std.List.minBy std.kernel.def.lessDepth |> std.Option.unwrap';
                  baseNode = {
                    inherit (minObj) parentDepth forkDepth;
                    meta = std.List.empty;
                    body = std.kernel.def.Body.Boundary obj;
                  };
                in
                std.kernel.def.resolve slotPath ([ baseNode ] ++ resends)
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
                origin
                parent
                path
                root
                self
                ;
              defs = std.kernel.def.ofParent resolved;
            }
          );

        ownForkDepth =
          collected.expanded
          |> std.List.map ({ forkDepth, ... }: forkDepth)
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
            origin
            parent
            path
            root
            ;
          meta = evalMeta (path ++ [ "__meta__" ]) (std.kernel.def.collectMeta collected.expanded);
          slots = {
            all = allSlotNames;
            own =
              collected.expanded
              |> std.List.filter ({ forkDepth, ... }: forkDepth == ownForkDepth)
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
        origin ? std.Option.Some path,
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
            origin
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
