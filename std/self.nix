{ self, std, ... }:
let
  documentOfMetadata =
    metadata:
    (metadata ? org.markdown.documentation) |> self.Bool.thenSome metadata.org.markdown.documentation;
  renderRelativePath = path: "." + (path |> self.String.join ".");
in
{
  merge =
    std.document ''
      Binary pipe-last merge monoid (`a |> std.merge b`, `std.merge.empty`, `std.merge.combine`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        conformsReducible = self |> std.test.implements std.Reducible;
        emptyIdentity =
          let
            sandbox = std.evaluate {
              t = (self.empty |> self 42) |> self self.empty;
            };
          in
          sandbox.t |> std.test.eq 42;
        concatCombinesLayers =
          let
            sandbox = std.evaluate {
              t = self.concat [
                { a = 1; }
                { b = 2; }
              ];
            };
          in
          (sandbox.t.a + sandbox.t.b) |> std.test.eq 3;
        whenFalseIsEmpty = (self.when false 1 == self.empty) |> std.test.ok;
      }
      <| {
        reducible- = std.Reducible;
      }
    );

  atom =
    std.document ''
      Marks a value or lazy thunk as an indivisible atom (neither inspected for tags nor evaluated as a Self object).
    ''
    <| {
      implicit =
        std.document ''
          Frozen Stage-0 implicit atom predicates (`evaluated`, `tag`, `derivation`).
        ''
        <| std.resend (prev: prev);
    };

  callable =
    std.document "Wraps `fn` into a callable attrset (`{ __functor = _: fn; }`), usable standalone as a Self object or merged into one."
    <| std.test.suite {
      callsUnderlying = ((self.callable (value: value + 1)) 41) |> std.test.eq 42;
      fitsFunction = (self.callable std.Function.id) |> std.test.fits std.Function;
    }
    <| (fn: { __functor = _: fn; });

  documentOf =
    std.document
      "Reads `org.markdown.documentation` from a Self object's mirror metadata as `Option<String>`."
      (object: self.metadataOf object |> documentOfMetadata);

  aggregate =
    std.document
      "Generic bottom-up mirror-metadata trie aggregator (`{ select; combine; }`), local to its `node` argument."
      (
        {
          select,
          combine,
        }:
        let
          tree = self.Function.fix (trie: {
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
                    ${self.List.head' path} = trie.atPath (self.List.tail' path) item;
                  };
                };

            fromTagTrie =
              item: tagNode:
              if item == self.merge.empty then
                trie.empty
              else if tagNode == true then
                {
                  direct = [ item ];
                  sub = self.Attrs.empty;
                }
              else if tagNode == false then
                trie.empty
              else if tagNode |> self.Value.lte self.Attrs then
                {
                  direct = self.List.empty;
                  sub =
                    self.keysOf tagNode
                    |> self.Attrs.fromKeys (key: trie.fromTagTrie item tagNode.${key})
                    |> self.Attrs.filter (child: !self.List.isEmpty child.direct || !self.Attrs.isEmpty child.sub);
                }
              else
                trie.empty;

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
                    key: trees |> self.List.filterMap ({ sub, ... }: sub |> self.Attrs.get key) |> trie.merge
                  );
              };

            extract =
              relativePath: node:
              let
                mirror = self.mirrorOf node;
              in
              mirror.slots.metadata
              |> self.Attrs.entries
              |> self.List.filterMap (
                { name, value }:
                select value
                |> self.Option.filter (self.cmp.ne false)
                |> self.Option.map (
                  tagNode:
                  let
                    item = node.${name};
                  in
                  if item == self.merge.empty then
                    trie.empty
                  else if tagNode == true then
                    trie.atPath (relativePath ++ [ name ]) item
                  else
                    trie.fromTagTrie item tagNode
                )
              )
              |> trie.merge;

            walk =
              relativePath: node:
              [ (trie.extract relativePath node) ]
              ++ (
                (self.mirrorOf node).slots.children
                |> self.Attrs.entries
                |> self.List.map ({ name, value }: trie.walk (relativePath ++ [ name ]) value)
              )
              |> trie.merge;

            materialize =
              keyPath: node:
              let
                subNodes =
                  node.sub |> self.Attrs.imap (key: subTree: subTree |> trie.materialize (keyPath ++ [ key ]));
                items =
                  node.direct ++ (subNodes |> self.Attrs.values |> self.List.flatMap (subNode: subNode._items))
                  |> self.List.unique;
              in
              subNodes
              // (
                !self.List.isEmpty items
                |> self.Bool.thenAttrs (
                  self.callable ({ }: combine keyPath items)
                  // {
                    _items = items;
                    __functionArgs = { };
                  }
                )
              );
          });
        in
        node: node |> tree.walk self.List.empty |> tree.materialize self.List.empty
      );

  documentsOf =
    std.document ''
      Extracts a JSON-safe documentation tree (`{ path; document; slots; children; }`) with paths relative to `node`.
    ''
    <| (
      let
        walk =
          relativePath: node:
          let
            mirror = self.mirrorOf node;
            document = documentOfMetadata mirror.metadata;
            children =
              mirror.slots.children
              |> self.Attrs.imap (name: child: walk (relativePath ++ [ name ]) child)
              |> self.Attrs.filter (
                child:
                (child.document |> self.Value.lte self.Option.Some)
                || !self.Attrs.isEmpty child.slots
                || !self.Attrs.isEmpty child.children
              );
            slots = mirror.slots.metadata |> self.Attrs.filterMap documentOfMetadata;
          in
          {
            path = renderRelativePath relativePath;
            inherit document slots children;
          };
      in
      walk self.List.empty
    );
}
