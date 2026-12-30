{ std, ... }:
{
  std.kernel = {
    expr = kind: fields: fields // { __self__ = kind; };
    isExpr = std.Attrs.containsKey "__self__";

    throwIf =
      cond: msg: value:
      if cond then throw msg else value;

    isAtom = value: std.atom.implicit |> std.Attrs.values |> std.List.any (pred: pred value);

    renderPath = path: "." + (path |> std.String.join ".");

    slot.isParent = std.String.endsWith "-";
    slot.isDunder = std.String.startsWith "__";
    slot.isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isDunder name;
    slot.isDefined = name: !std.kernel.slot.isParent name && name != "__mirror__";

    slot.names =
      layers:
      layers
      |> std.List.filterMap (
        { body, ... }: (body.kind == "attrs") |> std.Bool.thenSome (body.value |> std.Attrs.keys)
      )
      |> std.List.flatten
      |> std.List.unique;

    slot.defs =
      slotName: layers:
      layers
      |> std.List.filterMap (
        entry:
        if entry.body.kind == "attrs" then
          entry.body.value
          |> std.Attrs.get slotName
          |> std.Option.map (
            std.kernel.def.flatten {
              inherit (entry) parentDepth forkDepth;
            }
          )
        else
          std.Option.None
      )
      |> std.List.flatten;

    def.body = {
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

    def.isObject = { body, ... }: body.kind == "attrs" || body.kind == "object";
    def.isResend = { body, ... }: body.kind == "resend";

    # Classifies a slot's defs: if all non-resend definitions at the shallowest depth are objects,
    # returns `Some { objDefs; resends; }` (shadowing any deeper non-object definitions).
    def.classifyObject =
      xs:
      let
        split = xs |> std.List.partition std.kernel.def.isResend;
        resends = split.matched;
        nonResends = split.rest;
      in
      if std.List.isEmpty nonResends then
        std.Option.None
      else
        let
          minDepth = nonResends |> std.List.minBy std.kernel.def.lessDepth |> std.Option.unwrap';
          shallowest = nonResends |> std.List.filter (std.kernel.def.sameDepth minDepth);
        in
        if shallowest |> std.List.all std.kernel.def.isObject then
          let
            nonObjects = nonResends |> std.List.filter (d: !std.kernel.def.isObject d);
            objDefs =
              if std.List.isEmpty nonObjects then
                nonResends
              else
                let
                  barrier = nonObjects |> std.List.minBy std.kernel.def.lessDepth |> std.Option.unwrap';
                in
                nonResends |> std.List.filter (d: std.kernel.def.isObject d && std.kernel.def.lessDepth d barrier);
          in
          std.Option.Some { inherit objDefs resends; }
        else
          std.Option.None;

    def.collectMeta = defs: defs |> std.List.flatMap ({ meta, ... }: meta);

    def.lessDepth =
      a: b:
      a.parentDepth < b.parentDepth || (a.parentDepth == b.parentDepth && a.forkDepth < b.forkDepth);

    def.sameDepth = a: b: a.parentDepth == b.parentDepth && a.forkDepth == b.forkDepth;

    def.attachMeta =
      extraMeta: entries:
      if std.List.isEmpty extraMeta || std.List.isEmpty entries then
        entries
      else
        let
          first = std.List.head' entries;
          rest = std.List.tail' entries;
        in
        [ (first // { meta = extraMeta ++ first.meta; }) ] ++ rest;

    def.flatten =
      {
        parentDepth ? 0,
        forkDepth ? 0,
        meta ? std.List.empty,
      }:
      value:
      let
        entry = body: {
          inherit
            parentDepth
            forkDepth
            meta
            body
            ;
        };
      in
      if !std.kernel.isExpr value then
        [
          (entry (
            if builtins.isAttrs value && !std.kernel.isAtom value then
              std.kernel.def.body.attrs value
            else
              std.kernel.def.body.atom value
          ))
        ]
      else
        std.Attrs.get value.__self__ {
          empty = std.List.empty;
          object = [ (entry (std.kernel.def.body.object value.fn)) ];
          resend = [ (entry (std.kernel.def.body.resend value.fn)) ];
          atom =
            let
              unwrap = v: if (v ? __self__) && v.__self__ == "atom" then unwrap v.value else v;
            in
            [ (entry (std.kernel.def.body.atom (unwrap value.value))) ];
          merge =
            let
              next = {
                inherit parentDepth forkDepth;
              };
            in
            ((value.fst |> std.kernel.def.flatten next) ++ (value.snd |> std.kernel.def.flatten next))
            |> std.kernel.def.attachMeta meta;
          meta =
            let
              addedMeta = value.meta |> std.kernel.def.flatten { inherit parentDepth forkDepth; };
            in
            value.value
            |> std.kernel.def.flatten {
              inherit parentDepth forkDepth;
              meta = meta ++ addedMeta;
            };
        }
        |> std.Option.expect' "def.flatten: unknown __self__ kind '${toString value.__self__}'";

    def.ofParent =
      resolved:
      if std.isObject resolved.target then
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
              if winner.body.kind == "resend" then
                step rest
                |> std.Option.expect' "resend used on ${std.kernel.renderPath path} with no earlier definition"
                |> (
                  { value, ... }:
                  std.Option.Some {
                    value = winner.body.fn value;
                    inherit (winner) parentDepth forkDepth;
                  }
                )
              else
                std.Option.Some {
                  value = if winner.body.kind == "object" then std.object winner.body.fn else winner.body.value;
                  inherit (winner) parentDepth forkDepth;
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
          if entry.body.kind == "object" then
            entry.body.fn scope
            |> std.kernel.def.flatten {
              inherit (entry) parentDepth forkDepth;
            }
            |> expand
            |> std.kernel.def.attachMeta entry.meta
          else
            [ entry ]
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
                    if std.isObject resolved.target then (std.reflect resolved.target).origin else std.Option.None;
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

        defsBySlot = definedSlotNames |> std.Attrs.fromKeys (name: layers |> std.kernel.slot.defs name);

        classifiedBySlot =
          allSlotNames |> std.Attrs.fromKeys (name: std.kernel.def.classifyObject defsBySlot.${name});

        slots =
          definedSlotNames
          |> std.Attrs.fromKeys (
            slotName:
            let
              slotPath = path ++ [ slotName ];
              slotDefs = defsBySlot.${slotName};
            in
            if !std.kernel.slot.isDunder slotName then
              classifiedBySlot.${slotName}
              |> std.Option.mapOr (std.kernel.def.resolve slotPath slotDefs) (
                { objDefs, resends }:
                let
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
                      body = std.kernel.def.body.atom obj;
                    };
                  in
                  std.kernel.def.resolve slotPath ([ baseNode ] ++ resends)
              )
            else
              std.kernel.def.resolve slotPath slotDefs
          );

        isChildSlot =
          name:
          classifiedBySlot.${name}
          |> std.Option.mapOr false (
            { resends, ... }: std.List.isEmpty resends || std.isObject slots.${name}
          );

        parentViews =
          collected.resolvedParents
          |> std.Attrs.map (
            resolved:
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
            # Leaf-slot metadata only; child objects carry their own metadata on `child.__mirror__.meta`.
            meta =
              allSlotNames
              |> std.List.filter (name: !isChildSlot name)
              |> std.List.filterMap (
                slotName:
                let
                  metaDefs = defsBySlot.${slotName} |> std.kernel.def.collectMeta;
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
            children = allSlotNames |> std.List.filter isChildSlot |> std.Attrs.fromKeys (name: slots.${name});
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

  std.atom.implicit.evaluated = std.isObject;
}
