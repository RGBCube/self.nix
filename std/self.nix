{ std, org }:
let
  callable = fn: { __functor = _: fn; };
in
{
  define = std.kernel.expression.metadata { std.document = "Marks a lambda (`self: ...`) as an open Self object definition."; } std.kernel.expression.define;
  resend = std.kernel.expression.metadata { std.document = "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition."; } std.kernel.expression.resend;
  final = std.kernel.expression.metadata { std.document = "Marks a slot or object definition as final (forbids any child override, resend, or merge)."; } std.kernel.expression.final;

  metadata =
    std.kernel.expression.metadata {
      std.document = "Attaches a Self metadata definition (evaluated into the object/slot's metadata Self tree, which also holds kernel-owned `std.object.{path,slots}`) to any value or Self object; provides `of` and `of'`.";
    }
    <| (
      callable std.kernel.expression.metadata
      // {
        of = std.document "Returns the metadata Self object (`Option Object`) of `value` (`None` for non-objects)." std.kernel.metadataOf;
        of' = std.document "Returns the metadata Self object of an object, throwing on non-objects." (
          value: value |> std.metadata.of |> std.Option.expect' "std.metadata.of': expected an object"
        );
      }
    );

  Annotation =
    std.kernel.expression.metadata {
      std.document = "Prototype for metadata-attached annotations keyed automatically by `std.Path.of' self` (`attach`, callable shorthand, `of`, `of'`, `ofSlot`, `Foldable` over `{ path; annotation; target; }`, `tree`, and `aggregate` via `Trie` `Reducible`).";
    }
    <| std.kernel.expression.define (
      self:
      let
        keyPath = std.kernel.pathOf' self;
        read = metadata: metadata |> std.Attrs.getPath keyPath;
      in
      callable self.attach
      // {
        foldable- = std.Foldable;

        attach =
          std.kernel.expression.metadata {
            std.document = "Attaches `value` in metadata at `std.Path.of' self`.";
          }
          <| (value: std.kernel.expression.metadata (std.kernel.discover.nestPath keyPath value));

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
            "Extracts a JSON-safe pruned tree (`{ path; value; slots; children; }`) of this annotation under `node`."
          <| std.Function.fix (
            walk: relativePath: node:
            let
              metadata = std.metadata.of' node;
              inherit (metadata.std.object) slots;
            in
            {
              path = std.Path.display relativePath;
              value = read metadata;
              slots = slots |> std.Attrs.filterMap self.ofSlot;
              children =
                slots
                |> std.Attrs.filter (slot: slot.child or false)
                |> std.Attrs.imap (name: _: walk (relativePath ++ [ name ]) node.${name})
                |> std.Attrs.filter (
                  child:
                  (child.value |> std.Value.lte std.Option.Some)
                  || !std.Attrs.isEmpty child.slots
                  || !std.Attrs.isEmpty child.children
                );
            }
          ) std.Path.root;

        Trie =
          std.document
            "Hierarchical aggregation trie `Reducible` (`empty`, `combine`, `fromPath`, `fromTagTrie`, `fromEntry`, `materialize`)."
          <| std.define (trie: {
            reducible- = std.Reducible;

            empty = {
              direct = std.List.empty;
              sub = std.Attrs.empty;
            };

            combine =
              right: left: {
                direct = left.direct ++ right.direct;
                sub =
                  (left.sub |> std.Attrs.keys) ++ (right.sub |> std.Attrs.keys)
                  |> std.List.unique
                  |> std.Attrs.fromKeys (
                    key:
                    std.Option.anyOf [
                      (
                        left.sub
                        |> std.Attrs.get key
                        |> std.Option.flatMap (
                          leftChild:
                          right.sub
                          |> std.Attrs.get key
                          |> std.Option.map (rightChild: leftChild |> trie.combine rightChild)
                        )
                      )
                      (left.sub |> std.Attrs.get key)
                      (right.sub |> std.Attrs.get key)
                    ]
                    |> std.Option.unwrap'
                  );
              };

            fromPath =
              path: item:
              std.List.isEmpty path
              |>
                std.Bool.branch
                  {
                    direct = [ item ];
                    sub = std.Attrs.empty;
                  }
                  {
                    direct = std.List.empty;
                    sub = {
                      ${std.List.head' path} = trie.fromPath (std.List.tail' path) item;
                    };
                  };

            fromTagTrie =
              item: tagNode:
              std.Option.anyOf [
                (item == std.merge.empty |> std.Bool.thenSome trie.empty)
                (
                  tagNode == true
                  |> std.Bool.thenSome {
                    direct = [ item ];
                    sub = std.Attrs.empty;
                  }
                )
                (tagNode == false |> std.Bool.thenSome trie.empty)
                (
                  tagNode
                  |> std.Value.lte std.Attrs
                  |> std.Bool.thenSome {
                    direct = std.List.empty;
                    sub =
                      tagNode
                      |> std.Attrs.keys
                      |> std.Attrs.fromKeys (key: trie.fromTagTrie item tagNode.${key})
                      |> std.Attrs.filter (child: !std.List.isEmpty child.direct || !std.Attrs.isEmpty child.sub);
                  }
                )
              ]
              |> std.Option.unwrapOr trie.empty;

            fromEntry =
              {
                path,
                annotation,
                target,
              }:
              std.Option.anyOf [
                (annotation == false |> std.Bool.thenSome trie.empty)
                (target == std.merge.empty |> std.Bool.thenSome trie.empty)
                (annotation == true |> std.Bool.thenSome (trie.fromPath path target))
              ]
              |> std.Option.unwrapOr (trie.fromTagTrie target annotation)
              |> org.nixos.nix.eval.addErrorContext "while aggregating '${std.Path.display path}'";

            materialize =
              combine:
              std.Function.fix (
                step: keyPath: node:
                let
                  subNodes = node.sub |> std.Attrs.imap (key: step (keyPath ++ [ key ]));
                  items =
                    node.direct ++ (subNodes |> std.Attrs.values |> std.List.flatMap (subNode: subNode._items))
                    |> std.List.unique;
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
          });

        aggregate =
          std.document
            "Aggregates tagged items under `node` into a hierarchical callable trie (`node |> myAnnotation.aggregate combine`)."
          <| (combine: node: node |> self.foldMap self.Trie self.Trie.fromEntry |> self.Trie.materialize combine);
      }
    );

  document =
    std.kernel.expression.metadata {
      std.document = "Attaches markdown documentation (`std.document` in metadata) to any value or Self object; inherits `std.Annotation`.";
    }
    <| {
      annotation- = std.Annotation;
      attach = std.kernel.expression.resend (
        prev: text:
        text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text |> prev
      );
    };

  throwIf =
    std.document
      "Returns `value` unchanged when `cond` is false, or throws `message` when true (`value |> std.throwIf cond message`)."
    <| std.test.suite {
      falseReturnsValue = 42 |> std.throwIf false "boom" |> std.test.eq 42;
      trueThrows = std.test.throws (42 |> std.throwIf true "boom");
    }
    <| (
      cond: message: value:
      cond |> std.Bool.branch (throw message) value
    );

  throwIfNot =
    std.document
      "Returns `value` unchanged when `cond` is true, or throws `message` when false (`value |> std.throwIfNot cond message`)."
    <| std.test.suite {
      trueReturnsValue = 42 |> std.throwIfNot true "boom" |> std.test.eq 42;
      falseThrows = std.test.throws (42 |> std.throwIfNot false "boom");
    }
    <| (
      cond: message: value:
      value |> std.throwIf (!cond) message
    );

  seq =
    std.document ''
      Forces `forced` to weak head normal form before returning `value` (`value |> std.seq forced`); call `std.seq.deep` to force deeply.
    ''
    <| std.test.suite {
      forcesFirst = std.test.throws (42 |> std.seq (throw "forced"));
      returnsSecond = 42 |> std.seq 1 |> std.test.eq 42;
      fitsFunction = std.seq |> std.test.fits std.Function;
      deepForcesNested = std.test.throws (42 |> std.seq.deep { inner = throw "deep"; });
      deepReturnsSecond = std.test.eq 42 (42 |> std.seq.deep { inner = 1; });
    }
    <|
      callable std.__builtins.seq
      // {
        deep = std.document "Forces `forced` deeply (`builtins.deepSeq`) before returning `value` (`value |> std.seq.deep forced`)." std.__builtins.deepSeq;
      };

  callable =
    std.document
      "Nix `__functor`/`__functionArgs` callable wrapper primitives (`std.callable fn`, `withArguments`, `withSelf`, `is`, `isWrapper`, `argumentsOf`)."
    <| std.metadata {
      std.test.suite = {
        callsUnderlying = std.callable (value: value + 1) 41 |> std.test.eq 42;
        fitsFunction = std.callable std.Function.id |> std.test.fits std.Function;
        withArgumentsDeclaresArgs =
          std.callable.withArguments { a = false; } (arguments: arguments)
          |> std.Function.arguments
          |> std.test.eq { a = false; };
        isWrapperDetectsPlainCallable =
          (std.callable std.Function.id |> std.callable.isWrapper)
          && !(std.callable std.Function.id // { extra = 1; } |> std.callable.isWrapper)
          |> std.test.ok;
      };
    }
    <| {
      __functor = _: callable;
      withArguments = arguments: fn: {
        __functor = _: fn;
        __functionArgs = arguments;
      };
      withSelf = fn: { __functor = fn; };
      is = value: value ? __functor && std.__builtins.isFunction value.__functor;
      isWrapper =
        attrs:
        attrs ? __functor
        && (attrs |> std.Attrs.keys |> std.List.all (key: key == "__functor" || key == "__functionArgs"));
      argumentsOf =
        fn:
        fn ? __functor
        |> std.Bool.thenSome (
          fn.__functionArgs or (
            fn.__functor fn
            |> std.Option.takeIf (std.Value.lte std.Function)
            |> std.Option.mapOr { } std.Function.arguments
          )
        );
    };

  atom =
    std.document
      "Marks a value or lazy thunk as an indivisible atom (neither inspected for tags nor evaluated as a Self object); provides `is` and `implicit`."
      (
        callable std.kernel.expression.atom
        // {
          implicit = std.document "Stage-0 implicit atom predicates (`evaluated`, `tag`, `derivation`)." std.kernel.implicitAtoms;
          is =
            std.document "Returns whether `value` matches any implicit atom predicate (`std.atom.implicit`)."
            <| std.test.suite {
              taggedIsAtom = std.Option.None |> std.atom.is |> std.test.ok;
              objectIsAtom = std.Option |> std.atom.is |> std.test.ok;
              plainAttrsNotAtom = !({ a = 1; } |> std.atom.is) |> std.test.ok;
            }
            <| std.kernel.isAtom;
        }
      );

  merge =
    std.document ''
      Binary pipe-last merge monoid (`left |> std.merge right`, `std.merge.empty`, `std.merge.combine`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
    ''
    <| std.define (
      self:
      std.test.suite {
        conformsReducible = self |> std.test.implements std.Reducible;
        emptyIdentity =
          (std.object {
            result = self.empty |> self 42 |> self self.empty;
          }).result
          |> std.test.eq 42;
        concatCombinesLayers =
          (std.object {
            result = self.concat [
              { first = 1; }
              { second = 2; }
            ];
          }).result
          |> ({ first, second, ... }: first + second)
          |> std.test.eq 3;
        whenFalseIsEmpty = self.when false 1 == self.empty |> std.test.ok;
      }
      <|
        std.callable self.combine
        // {
          reducible- = std.Reducible;
          empty = std.atom std.kernel.expression.empty;
          combine = std.kernel.expression.merge;
        }
    );
}
