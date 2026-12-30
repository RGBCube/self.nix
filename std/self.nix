{ std }:
let
  documentOfMetadata =
    metadata:
    (metadata ? org.markdown.documentation) |> std.Bool.thenSome metadata.org.markdown.documentation;
  renderRelativePath = path: "." + (path |> std.String.join ".");
  documentBoot = text: {
    __self__ = "metadata";
    metadata.org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    value = {
      __self__ = "resend";
      fn = prev: prev;
    };
  };
in
{
  object = documentBoot "Marks a lambda (`self: ...`) as a Self object definition.";
  resend = documentBoot "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition.";
  metadata = documentBoot "Attaches a Self metadata definition (evaluated into the object/slot mirror's `.metadata` Self tree) to any value or Self object.";
  document = documentBoot "Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object.";
  isObject = documentBoot "Returns whether `value` is an evaluated Self object (carries `__mirror__`).";
  isAtom =
    std.test.suite {
      taggedIsAtom = (std.Option.None |> std.isAtom) |> std.test.ok;
      objectIsAtom = (std.Option |> std.isAtom) |> std.test.ok;
      plainAttrsNotAtom = !({ a = 1; } |> std.isAtom) |> std.test.ok;
    }
    <| documentBoot "Returns whether `value` matches any implicit atom predicate (`std.atom.implicit`).";
  mirrorOf = documentBoot "Returns the local Self mirror (`{ metadata; slots; }`) of an object.";
  metadataOf = documentBoot "Returns the metadata Self object (`(std.mirrorOf object).metadata`) of an object.";
  keysOf = documentBoot "Returns the regular slot names of a Self object, or the attribute keys of a plain Nix attrset.";
  evaluate = documentBoot "Evaluates a standalone local Self root object from `definition` (zero implicit globals).";
  when = documentBoot "Conditional definition (`std.merge.empty` when false, the monoid identity).";
  throwIf =
    std.test.suite {
      falseReturnsValue = (42 |> std.throwIf false "boom") |> std.test.eq 42;
      trueThrows = std.test.throws (42 |> std.throwIf true "boom");
    }
    <| documentBoot "Returns `value` unchanged when `cond` is false, or throws `message` when true (`value |> std.throwIf cond message`).";

  callable =
    std.test.suite {
      callsUnderlying = ((std.callable (value: value + 1)) 41) |> std.test.eq 42;
      fitsFunction = (std.callable std.Function.id) |> std.test.fits std.Function;
    }
    <| documentBoot "Wraps `fn` into a callable attrset (`{ __functor = _: fn; }`), usable standalone as a Self object or merged into one.";

  merge =
    std.document ''
      Binary pipe-last merge monoid (`left |> std.merge right`, `std.merge.empty`, `std.merge.combine`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
    ''
    <| std.object (
      self:
      std.test.suite {
        conformsReducible = self |> std.test.implements std.Reducible;
        emptyIdentity =
          let
            sandbox = std.evaluate {
              result = (self.empty |> self 42) |> self self.empty;
            };
          in
          sandbox.result |> std.test.eq 42;
        concatCombinesLayers =
          let
            sandbox = std.evaluate {
              result = self.concat [
                { first = 1; }
                { second = 2; }
              ];
            };
          in
          (sandbox.result.first + sandbox.result.second) |> std.test.eq 3;
        whenFalseIsEmpty = (self.when false 1 == self.empty) |> std.test.ok;
      }
      <| {
        reducible- = std.Reducible;
        __functor = self: self.combine;
        empty = std.atom std.kernel.empty;
        combine = std.kernel.merge;
      }
    );

  atom =
    std.document ''
      Marks a value or lazy thunk as an indivisible atom (neither inspected for tags nor evaluated as a Self object).
    ''
    <| {
      implicit = documentBoot ''
        Frozen Stage-0 implicit atom predicates (`evaluated`, `tag`, `derivation`).
      '';
    };

  documentOf =
    std.document
      "Reads `org.markdown.documentation` from a Self object's mirror metadata as `Option<String>`."
      (object: std.metadataOf object |> documentOfMetadata);

  aggregate =
    std.document
      "Generic bottom-up mirror-metadata trie aggregator (`{ select; combine; }`), local to its `node` argument."
      (
        {
          select,
          combine,
        }:
        let
          tree = std.Function.fix (trie: {
            empty = {
              direct = std.List.empty;
              sub = std.Attrs.empty;
            };

            atPath =
              path: item:
              if std.List.isEmpty path then
                {
                  direct = [ item ];
                  sub = std.Attrs.empty;
                }
              else
                {
                  direct = std.List.empty;
                  sub = {
                    ${std.List.head' path} = trie.atPath (std.List.tail' path) item;
                  };
                };

            fromTagTrie =
              item: tagNode:
              if item == std.merge.empty then
                trie.empty
              else if tagNode == true then
                {
                  direct = [ item ];
                  sub = std.Attrs.empty;
                }
              else if tagNode == false then
                trie.empty
              else if tagNode |> std.Value.lte std.Attrs then
                {
                  direct = std.List.empty;
                  sub =
                    std.keysOf tagNode
                    |> std.Attrs.fromKeys (key: trie.fromTagTrie item tagNode.${key})
                    |> std.Attrs.filter (child: !std.List.isEmpty child.direct || !std.Attrs.isEmpty child.sub);
                }
              else
                trie.empty;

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
                    key: trees |> std.List.filterMap ({ sub, ... }: sub |> std.Attrs.get key) |> trie.merge
                  );
              };

            extract =
              relativePath: node:
              let
                mirror = std.mirrorOf node;
              in
              mirror.slots.metadata
              |> std.Attrs.entries
              |> std.List.filterMap (
                { name, value }:
                select value
                |> std.Option.filter (std.cmp.ne false)
                |> std.Option.map (
                  tagNode:
                  let
                    item = node.${name};
                  in
                  if item == std.merge.empty then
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
                (std.mirrorOf node).slots.children
                |> std.Attrs.entries
                |> std.List.map ({ name, value }: trie.walk (relativePath ++ [ name ]) value)
              )
              |> trie.merge;

            materialize =
              keyPath: node:
              let
                subNodes =
                  node.sub |> std.Attrs.imap (key: subTree: subTree |> trie.materialize (keyPath ++ [ key ]));
                items =
                  node.direct ++ (subNodes |> std.Attrs.values |> std.List.flatMap (subNode: subNode._items))
                  |> std.List.unique;
              in
              subNodes
              // (
                !std.List.isEmpty items
                |> std.Bool.thenAttrs (
                  std.callable ({ }: combine keyPath items)
                  // {
                    _items = items;
                    __functionArgs = { };
                  }
                )
              );
          });
        in
        node: node |> tree.walk std.List.empty |> tree.materialize std.List.empty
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
            mirror = std.mirrorOf node;
            document = documentOfMetadata mirror.metadata;
            children =
              mirror.slots.children
              |> std.Attrs.imap (name: child: walk (relativePath ++ [ name ]) child)
              |> std.Attrs.filter (
                child:
                (child.document |> std.Value.lte std.Option.Some)
                || !std.Attrs.isEmpty child.slots
                || !std.Attrs.isEmpty child.children
              );
            slots = mirror.slots.metadata |> std.Attrs.filterMap documentOfMetadata;
          in
          {
            path = renderRelativePath relativePath;
            inherit document slots children;
          };
      in
      walk std.List.empty
    );
}
