{ std, ... }:
{
  std = std.object (
    { self, ... }:
    let
      docOfMeta = self.Attrs.getPath [
        "org"
        "markdown"
        "documentation"
      ];
    in
    {
      merge =
        std.doc ''
          Binary pipe-last merge monoid (`a |> std.merge b`, `std.merge.empty`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
        ''
        <| std.object (
          { self, std, ... }:
          std.test.suite {
            conformsMonoid = self |> std.test.implements std.Monoid;
            emptyIdentity =
              let
                forked =
                  std.lobby
                  |> std.fork {
                    t = (self.empty |> self 42) |> self self.empty;
                  };
              in
              forked.t |> std.test.eq 42;
            concatCombinesLayers =
              let
                forked =
                  std.lobby
                  |> std.fork {
                    t = self.concat [
                      { a = 1; }
                      { b = 2; }
                    ];
                  };
              in
              (forked.t.a + forked.t.b) |> std.test.eq 3;
            whenFalseIsEmpty = (self.when false 1 == self.empty) |> std.test.ok;
          }
          <| {
            monoid- = std.Monoid;
          }
        );

      boundary =
        std.doc ''
          Marks the Self/Nix boundary: treats a value or lazy thunk as opaque (neither inspected for tags nor evaluated as a Self object).
        ''
        <| std.object (
          { std, ... }:
          {
            implicit =
              std.doc ''
                Extensible predicates (`value -> Bool`) for attrsets automatically treated as boundary values rather than open Self objects.
                Modules register their own predicates here (e.g. `kernel` registers `evaluated`, `attrs` registers `derivation`, `value` registers `tag`).
              ''
              <| { };
          }
        );

      meta =
        std.doc ''
          Attaches a Self metadata definition (evaluated into the object/slot mirror's `.meta` Self tree) to any value or Self object.
        ''
        <| std.resend std.Function.id;

      doc =
        std.doc ''
          Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object.
        ''
        <| std.resend std.Function.id;

      docOf =
        std.doc
          "Reads `org.markdown.documentation` from a Self object's mirror metadata as `Option<String>`."
          (obj: docOfMeta (self.reflect obj).meta);

      aggregate =
        std.doc "Generic bottom-up mirror-metadata trie aggregator (`{ metaPath; combine; }`), built on `std.reflect`."
          (
            {
              metaPath,
              combine,
            }:
            let
              tree = self.Function.fix (t: {
                empty = {
                  direct = self.List.empty;
                  sub = self.Attrs.empty;
                };

                atPath =
                  path: item:
                  if self.List.isEmpty path then
                    {
                      direct = [ item ];
                      sub = self.Attrs.empty;
                    }
                  else
                    {
                      direct = self.List.empty;
                      sub = {
                        ${builtins.head path} = t.atPath (builtins.tail path) item;
                      };
                    };

                fromTagTrie =
                  item: tagNode:
                  if item == self.merge.empty then
                    t.empty
                  else if tagNode == true then
                    {
                      direct = [ item ];
                      sub = self.Attrs.empty;
                    }
                  else if tagNode == false || tagNode == null then
                    t.empty
                  else if
                    self.kernel.isEvaluated tagNode
                    || (builtins.isAttrs tagNode && !(tagNode |> self.Attrs.containsKey "__tag__"))
                  then
                    {
                      direct = self.List.empty;
                      sub =
                        self.kernel.keysOf tagNode
                        |> self.Attrs.fromKeys (key: t.fromTagTrie item tagNode.${key})
                        |> self.Attrs.filter (_: child: !self.List.isEmpty child.direct || !self.Attrs.isEmpty child.sub);
                    }
                  else
                    t.empty;

                merge =
                  trees:
                  let
                    subKeys = trees |> self.List.flatMap ({ sub, ... }: sub |> self.Attrs.keys) |> self.List.unique;
                  in
                  {
                    direct = trees |> self.List.flatMap ({ direct, ... }: direct);
                    sub =
                      subKeys
                      |> self.Attrs.fromKeys (
                        key: trees |> self.List.filterMap ({ sub, ... }: sub |> self.Attrs.get key) |> t.merge
                      );
                  };

                extract =
                  node:
                  let
                    m = self.reflect node;
                  in
                  m.slots.meta
                  |> self.Attrs.filter (name: _: !(m.slots.children |> self.Attrs.containsKey name))
                  |> self.Attrs.entries
                  |> self.List.filterMap (
                    { name, value }:
                    value
                    |> self.Attrs.getPath metaPath
                    |> self.Option.map (
                      tagNode:
                      let
                        item = node.${name};
                      in
                      if item == self.merge.empty then
                        t.empty
                      else if tagNode == true then
                        t.atPath (m.path ++ [ name ]) item
                      else
                        t.fromTagTrie item tagNode
                    )
                  )
                  |> t.merge;

                walk =
                  node:
                  [ (t.extract node) ]
                  ++ ((self.reflect node).slots.children |> self.Attrs.values |> self.List.map t.walk)
                  |> t.merge;

                materialize =
                  keyPath: node:
                  let
                    subNodes = node.sub |> self.Attrs.map (key: subTree: subTree |> t.materialize (keyPath ++ [ key ]));
                    items =
                      node.direct ++ (subNodes |> self.Attrs.values |> self.List.flatMap (subNode: subNode._items))
                      |> self.List.unique;
                  in
                  subNodes
                  // (
                    !self.List.isEmpty items
                    |> self.Bool.thenAttrs (
                      self.Function.callable ({ }: combine keyPath items)
                      // {
                        _items = items;
                        __functionArgs = { };
                      }
                    )
                  );
              });
            in
            node: node |> tree.walk |> tree.materialize self.List.empty
          );

      docsOf =
        std.doc ''
          Extracts a JSON-safe documentation tree (`{ path; doc; slots; children; }`) rooted at `node` from mirror metadata (`org.markdown.documentation`).
        ''
        <| (
          let
            walk =
              node:
              let
                m = self.reflect node;
                doc = docOfMeta m.meta;
                children =
                  m.slots.children
                  |> self.Attrs.map (_: walk)
                  |> self.Attrs.filter (
                    _: child:
                    child.doc != self.Option.None
                    || !self.Attrs.isEmpty child.slots
                    || !self.Attrs.isEmpty child.children
                  );
                slots =
                  m.slots.meta
                  |> self.Attrs.filter (name: _: !(m.slots.children |> self.Attrs.containsKey name))
                  |> self.Attrs.filterMap (_: docOfMeta);
              in
              {
                path = self.pathOf node;
                inherit doc slots children;
              };
          in
          walk
        );
    }
  );
}
