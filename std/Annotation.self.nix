{ std, org }:
std.metadata {
  std.document = "Prototype for metadata-attached annotations keyed automatically by `std.Path.of' self` (`attach`, callable shorthand, `of`, `of'`, `ofSlot`, `Foldable` over `{ path; annotation; target; }`, `tree`, and `aggregate`).";
  std.test =
    let
      sample = std.object (
        std.define (root: {
          tag.annotation- = std.Annotation;
          item =
            root.tag "obj-tag"
            <| {
              leaf = root.tag "leaf-tag" <| 42;
              lazy = root.tag "lazy-tag" <| std.atom (throw "must stay lazy");
            };
        })
      );
    in
    {
      implementsFoldable = std.Annotation |> std.test.implements std.Foldable;
      ofAndOfBang = {
        present =
          (sample.item |> sample.tag.of) == std.Option.Some "obj-tag"
          && (sample.item |> sample.tag.of') == "obj-tag"
          && (sample |> sample.tag.of) == std.Option.None
          |> std.test.ok;
        missingThrows = sample |> sample.tag.of' |> std.test.throws;
      };
      foldableStaysLazy =
        (
          sample
          |> sample.tag.toList
          |> std.List.map ({ path, annotation, ... }: {
            path = std.Path.display path;
            inherit annotation;
          })
        )
        |> std.test.eq [
          {
            path = "$.item";
            annotation = "obj-tag";
          }
          {
            path = "$.item.lazy";
            annotation = "lazy-tag";
          }
          {
            path = "$.item.leaf";
            annotation = "leaf-tag";
          }
        ];
      treePrunesUnannotated =
        (sample |> sample.tag.tree)
        |> std.test.eq {
          path = "$";
          annotation = std.Option.None;
          slots = { };
          children.item = {
            path = "$.item";
            annotation = std.Option.Some "obj-tag";
            slots = {
              lazy = "lazy-tag";
              leaf = "leaf-tag";
            };
            children = { };
          };
        };
    };
}
<| std.define (
  self:
  let
    keyPath = std.Path.of' self;
    read = metadata: metadata |> std.Attrs.getPath keyPath;
  in
  { __functor = _: self.attach; }
  // {
    foldable- = std.Foldable;

    attach =
      std.metadata {
        std.document = "Attaches `value` in metadata at `std.Path.of' self`.";
      }
      <| (value: std.metadata (std.Attrs.fromPath keyPath value));

    of =
      std.document
        "Reads this annotation from `object`'s metadata as `Option Any` (`None` for non-objects or absent)."
      <| (object: object |> std.metadata.of |> std.Option.flatMap read);

    of' =
      std.document "Reads this annotation from `object`'s metadata, throwing if absent."
      <| (
        object:
        object
        |> self.of
        |> std.Option.expect' "${std.Path.display keyPath}.of': missing annotation"
      );

    ofSlot =
      std.document "Reads this annotation from a `std.object.slots.<name>` metadata entry as `Option Any`."
      <| (slot: slot |> std.Attrs.get "metadata" |> std.Option.flatMap read);

    fold =
      std.document
        "Folds every `{ path; annotation; target; }` attachment under `node` in pre-order (keeping `target` lazy)."
      <| (
        init: fn:
        std.Function.fix (
          walk: relativePath: acc: node:
          let
            metadata = std.metadata.of' node;
            entries = metadata.std.object.slots |> std.Attrs.entries;
            afterOwn =
              read metadata
              |> std.Option.mapOr acc (
                annotation:
                fn acc {
                  path = relativePath;
                  inherit annotation;
                  target = node;
                }
              );
            afterSlots =
              entries
              |> std.List.fold afterOwn (
                acc':
                { name, value }:
                self.ofSlot value
                |> std.Option.mapOr acc' (
                  annotation:
                  fn acc' {
                    path = relativePath ++ [ name ];
                    inherit annotation;
                    target = node.${name};
                  }
                )
              );
          in
          entries
          |> std.List.fold afterSlots (
            acc':
            { name, value }:
            value.child or false
            |> std.Bool.branch (walk (relativePath ++ [ name ]) acc' node.${name}) acc'
          )
        ) std.Path.root init
      );

    tree =
      std.document
        "Extracts a JSON-safe pruned tree (`{ path; annotation; slots; children; }`) of this annotation under `node`."
      <| std.Function.fix (
        walk: relativePath: node:
        let
          metadata = std.metadata.of' node;
          inherit (metadata.std.object) slots;
        in
        {
          path = std.Path.display relativePath;
          annotation = read metadata;
          slots = slots |> std.Attrs.filterMap self.ofSlot;
          children =
            slots
            |> std.Attrs.filter (slot: slot.child or false)
            |> std.Attrs.mapWithKey (name: _: walk (relativePath ++ [ name ]) node.${name})
            |> std.Attrs.filter (
              child:
              (child.annotation |> std.Contract.lte std.Option.Some)
              || !std.Attrs.isEmpty child.slots
              || !std.Attrs.isEmpty child.children
            );
        }
      ) std.Path.root;

    aggregate =
      std.document
        "Aggregates tagged items under `node` into a hierarchical callable trie (`node |> myAnnotation.aggregate combine`)."
      <| (
        let
          empty = {
            direct = std.List.empty;
            sub = std.Attrs.empty;
          };

          merge =
            right: left: {
              direct = left.direct ++ right.direct;
              sub =
                [
                  left.sub
                  right.sub
                ]
                |> std.Attrs.concatWith (_: std.List.fold empty (acc: child: acc |> merge child));
            };

          fromTag =
            item: tagNode:
            std.Option.anyOf [
              (item == std.merge.empty |> std.Bool.thenSome empty)
              (
                tagNode == true
                |> std.Bool.thenSome {
                  direct = [ item ];
                  sub = std.Attrs.empty;
                }
              )
              (tagNode == false |> std.Bool.thenSome empty)
              (
                tagNode
                |> std.Contract.lte std.Attrs
                |> std.Bool.thenSome {
                  direct = std.List.empty;
                  sub =
                    tagNode
                    |> std.Attrs.keys
                    |> std.Attrs.fromKeys (key: fromTag item tagNode.${key})
                    |> std.Attrs.filter (child: !std.List.isEmpty child.direct || !std.Attrs.isEmpty child.sub);
                }
              )
            ]
            |> std.Option.unwrapOr empty;

          materialize =
            combine:
            std.Function.fix (
              step: keyPath: node:
              let
                subNodes = node.sub |> std.Attrs.mapWithKey (key: step (keyPath ++ [ key ]));
                items =
                  node.direct ++ (subNodes |> std.Attrs.values |> std.List.flatMap (subNode: subNode._items))
                  |> std.List.deduplicate;
              in
              subNodes
              // (
                !std.List.isEmpty items
                |> std.Bool.thenAttrs (
                  std.callable.withArguments { } (
                    { }:
                    combine keyPath items
                    |> org.nixos.nix.eval.addErrorContext "while materializing aggregate '${std.Path.display keyPath}'"
                  )
                  // {
                    _items = items;
                  }
                )
              )
            ) std.Path.root;
        in
        combine: node:
        node
        |> self.fold empty (
          acc:
          {
            path,
            annotation,
            target,
          }:
          acc
          |> merge (
            std.Option.anyOf [
              (annotation == false |> std.Bool.thenSome empty)
              (target == std.merge.empty |> std.Bool.thenSome empty)
              (
                annotation == true
                |> std.Bool.thenSome (
                  std.Function.fix (
                    atPath: remaining:
                    std.List.isEmpty remaining
                    |>
                      std.Bool.branch
                        {
                          direct = [ target ];
                          sub = std.Attrs.empty;
                        }
                        {
                          direct = std.List.empty;
                          sub.${std.List.head' remaining} = atPath (std.List.tail' remaining);
                        }
                  ) path
                )
              )
            ]
            |> std.Option.unwrapOr (fromTag target annotation)
            |> org.nixos.nix.eval.addErrorContext "while aggregating '${std.Path.display path}'"
          )
        )
        |> materialize combine
      );
  }
)
