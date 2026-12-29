{ std, ... }:
{
  std.object =
    std.doc "Marks a lambda (`{ std, self, ... }: ...`) as a Self object definition."
    <| std.kernel.tag.instance std.kernel.tag.types.object;
  std.resend =
    std.doc "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition."
    <| std.kernel.tag.instance std.kernel.tag.types.resend;
  std.merge =
    std.doc "Merges a list of slot or object definitions (`merge [ ]` is the monoid identity)."
    <| std.kernel.tag.instance std.kernel.tag.types.merge;
  std.boundary =
    std.doc "Marks the Self/Nix boundary: treats a value or lazy thunk as opaque (neither inspected for tags nor evaluated as a Self object)."
    <| (
      std.trivial.functor (std.kernel.tag.instance std.kernel.tag.types.boundary)
      // {
        implicit =
          std.doc ''
            Extensible predicates (`value -> Bool`) for attrsets automatically treated as boundary values rather than open Self objects.
            Modules register their own predicates here (e.g. `kernel` registers `evaluated`, `attrs` registers `derivation`, `type` registers `type`).
          ''
          <| { };
      }
    );

  std.order =
    let
      toList = x: if x |> std.Type.memberOf std.List then x else [ x ];
    in
    std.doc ''
      Systemd-style DAG ordering combinators (`normal`, `label`, `before`, `after`, `between`, `early`, `late`, `finalize`).
    ''
    <| (
      std.trivial.functor (
        spec: value:
        let
          prev =
            value
            |> std.kernel.tag.get std.kernel.tag.types.order
            |> std.Option.unwrapOr std.kernel.def.emptyOrder;
        in
        (if std.kernel.tag.isTagged value then value else std.merge [ value ])
        // (std.kernel.def.mergeOrder prev spec |> std.kernel.tag.instance std.kernel.tag.types.order)
      )
      // {
        normal = "normal";
        label = name: std.order { labels = [ name ]; };
        before = target: std.order { before = toList target; };
        after = target: std.order { after = toList target; };
        between =
          lo: hi:
          std.order {
            after = toList lo;
            before = toList hi;
          };
        early = std.order { before = [ "normal" ]; };
        late = std.order { after = [ "normal" ]; };
        finalize = std.order {
          labels = [ "finalize" ];
          after = [ "normal" ];
        };
      }
    );

  std.reflect =
    std.doc
      "Returns the Self mirror (`{ baseStd; defs; parent; path; root; doc; slots; }`) of an object."
      (
        value:
        value.__mirror__
        |> std.trivial.throwIf (!std.kernel.isEvaluated value) "reflect: expected an object"
      );

  std.pathOf = std.doc "Renders an object's dotted lobby path (e.g. `.example.Color`)." (
    obj: (std.reflect obj).path |> std.kernel.renderPath
  );

  std.fork =
    std.doc ''
      Copy-on-Write forks a Self object (or a root lobby) with `delta` layered at higher precedence.
      Forking a root lobby re-roots `root` inside the fork so transitive lookups see the overlaid definitions.
    ''
    <| (
      delta: target:
      let
        m = std.reflect target;
      in
      std.kernel.runtime.evalObject {
        inherit (m)
          baseStd
          parent
          path
          root
          ;
        defs =
          (m.defs |> std.List.map (entry: entry // { depth = entry.depth + 1; }))
          ++ (delta |> std.kernel.def.flatten { });
      }
    );

  std.when = std.doc "Conditional definition (`std.merge [ ]` when false, the monoid identity)." (
    condition: content: if condition then content else std.merge std.List.empty
  );

  std.contract =
    std.doc
      ''
        Type/invariant check built on `std.resend` + `std.order`.
        Accepts any type or value (via `std.Type.from`); a bare `contract T` with no default makes the slot required.
      ''
      (
        type:
        let
          type' = std.Type.from type;
        in
        std.resend (std.Type.check' type')
        |> std.order {
          labels = [ "contract" ];
          after = [
            "normal"
            "finalize"
          ];
        }
      );

  std.aggregate =
    std.doc "Generic dual-axis bottom-up trie aggregator (`builds` / `runs`), built on `std.reflect`."
      (
        {
          slot,
          combine,
        }:
        let
          tree = std.trivial.fix (t: {
            empty = {
              direct = std.List.empty;
              sub = std.Attrs.empty;
            };

            extract =
              node:
              let
                collect =
                  value:
                  if value == std.merge std.List.empty then
                    t.empty
                  else if std.kernel.isEvaluated value then
                    {
                      direct = std.List.empty;
                      sub =
                        (std.reflect value).slots.all
                        |> std.Attrs.fromKeys (key: collect value.${key})
                        |> std.Attrs.filter (_: child: !std.List.isEmpty child.direct || !std.Attrs.isEmpty child.sub);
                    }
                  else
                    {
                      direct = [ value ];
                      sub = std.Attrs.empty;
                    };
              in
              node |> std.Attrs.get slot |> std.Option.mapOr t.empty collect;

            merge =
              trees:
              let
                subKeys = trees |> std.List.flatMap ({ sub, ... }: sub |> std.Attrs.keys) |> std.List.unique;
              in
              {
                direct = trees |> std.List.flatMap ({ direct, ... }: direct);
                sub =
                  subKeys
                  |> std.Attrs.fromKeys (
                    key: trees |> std.List.filterMap ({ sub, ... }: sub |> std.Attrs.get key) |> t.merge
                  );
              };

            walk =
              node:
              [ (t.extract node) ]
              ++ (
                (std.reflect node).slots.children
                |> std.Attrs.filter (name: _: name |> std.cmp.ne slot)
                |> std.Attrs.values
                |> std.List.map t.walk
              )
              |> t.merge;

            materialize =
              keyPath: node:
              let
                subNodes = node.sub |> std.Attrs.map (key: subTree: subTree |> t.materialize (keyPath ++ [ key ]));
                items =
                  node.direct ++ (subNodes |> std.Attrs.values |> std.List.flatMap (subNode: subNode._items))
                  |> std.List.unique;
              in
              subNodes
              // (
                !std.List.isEmpty items
                |> std.Bool.thenAttrs (
                  std.trivial.functor ({ }: combine keyPath items)
                  // {
                    _items = items;
                    __functionArgs = { };
                  }
                )
              );
          });
        in
        node: node |> tree.walk |> tree.materialize std.List.empty
      );

  std.docsOf =
    std.doc ''
      Extracts a JSON-safe documentation tree (`{ path; doc; slots; children; }`) rooted at `node`.
    ''
    <| (
      let
        walk =
          node:
          let
            m = std.reflect node;
            children =
              m.slots.children
              |> std.Attrs.map (_: walk)
              |> std.Attrs.filter (
                _: child:
                child.doc != std.Option.None || !std.Attrs.isEmpty child.slots || !std.Attrs.isEmpty child.children
              );
            slots =
              m.slots.docs |> std.Attrs.filter (name: _: !(m.slots.children |> std.Attrs.containsKey name));
          in
          {
            path = std.pathOf node;
            doc = m.doc;
            inherit slots children;
          };
      in
      walk
    );
}
