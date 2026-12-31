{ std, org }:
let
  document =
    text:
    std.kernel.expression.metadata {
      org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    };
  documentOfMetadata =
    metadata:
    metadata ? org.markdown.documentation |> std.Bool.thenSome metadata.org.markdown.documentation;
in
{
  object = document "Marks a lambda (`self: ...`) as a Self object definition." std.kernel.expression.object;
  module = document "Marks a root-scoped lambda (`{ std, ... }: ...`) as a Self module definition." std.kernel.expression.module;
  resend = document "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition." std.kernel.expression.resend;
  metadata = document "Attaches a Self metadata definition (evaluated into the object/slot mirror's `.metadata` Self tree) to any value or Self object." std.kernel.expression.metadata;
  document = document "Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object." document;

  isObject = document "Returns whether `value` is an evaluated Self object (carries a valid sealed `__mirror`)." std.kernel.isObject;

  isAtom =
    document "Returns whether `value` matches any implicit atom predicate (`std.atom.implicit`)."
    <| std.test.suite {
      taggedIsAtom = std.Option.None |> std.isAtom |> std.test.ok;
      objectIsAtom = std.Option |> std.isAtom |> std.test.ok;
      plainAttrsNotAtom = !({ a = 1; } |> std.isAtom) |> std.test.ok;
    }
    <| std.kernel.isAtom;

  mirrorOf = document "Returns the local Self mirror (`Option { metadata; slots; }`) of `value` (`None` for non-objects)." std.kernel.mirrorOf;
  mirrorOf' = document "Returns the local Self mirror (`{ metadata; slots; }`) of an object, throwing on non-objects." std.kernel.mirrorOf';

  metadataOf =
    document "Returns the metadata Self object (`Option Object`) of `value` (`None` for non-objects)."
      (value: value |> std.mirrorOf |> std.Option.map ({ metadata, ... }: metadata));

  metadataOf' = document "Returns the metadata Self object of an object, throwing on non-objects." (
    value: value |> std.metadataOf |> std.Option.expect' "std.metadataOf': expected an object"
  );

  when = document "Conditional definition (`std.merge.empty` when false, the monoid identity)." (
    cond: content: cond |> std.Bool.branch content std.kernel.expression.empty
  );

  throwIf =
    document "Returns `value` unchanged when `cond` is false, or throws `message` when true (`value |> std.throwIf cond message`)."
    <| std.test.suite {
      falseReturnsValue = 42 |> std.throwIf false "boom" |> std.test.eq 42;
      trueThrows = std.test.throws (42 |> std.throwIf true "boom");
    }
    <| (
      cond: message: value:
      cond |> std.Bool.branch (throw message) value
    );

  throwIfNot =
    std.document "Returns `value` unchanged when `cond` is true, or throws `message` when false (`value |> std.throwIfNot cond message`)."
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
      deepReturnsSecond = 42 |> std.seq.deep { inner = 1; } |> std.test.eq 42;
    }
    <|
      std.callable std.__builtins.seq
      // {
        deep = std.document "Forces `forced` deeply (`builtins.deepSeq`) before returning `value` (`value |> std.seq.deep forced`)." std.__builtins.deepSeq;
      };

  callable =
    document "Nix `__functor`/`__functionArgs` callable wrapper primitives (`std.callable fn`, `withArguments`, `withSelf`, `is`, `isWrapper`, `argumentsOf`)."
    <| std.test.suite {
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
    }
    <| {
      __functor = _: fn: { __functor = _: fn; };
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
    document
      "Marks a value or lazy thunk as an indivisible atom (neither inspected for tags nor evaluated as a Self object)."
      (
        std.callable std.kernel.expression.atom
        // {
          implicit = document "Stage-0 implicit atom predicates (`evaluated`, `tag`, `derivation`)." std.kernel.implicitAtoms;
        }
      );

  merge =
    std.document ''
      Binary pipe-last merge monoid (`left |> std.merge right`, `std.merge.empty`, `std.merge.combine`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
    ''
    <| std.object (
      self:
      std.test.suite {
        conformsReducible = self |> std.test.implements std.Reducible;
        emptyIdentity =
          (std.evaluate {
            result = self.empty |> self 42 |> self self.empty;
          }).result
          |> std.test.eq 42;
        concatCombinesLayers =
          (std.evaluate {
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

  documentOf =
    std.document
      "Reads `org.markdown.documentation` from a Self object's mirror metadata as `Option<String>` (`None` for non-objects)."
      (object: object |> std.metadataOf |> std.Option.flatMap documentOfMetadata);

  aggregate =
    std.document
      "Generic bottom-up mirror-metadata trie aggregator (`{ select; combine; }`), local to its `node` argument."
      (
        {
          select,
          combine,
        }:
        std.Function.fix (trie: {
          empty = {
            direct = std.List.empty;
            sub = std.Attrs.empty;
          };

          atPath =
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
                    ${std.List.head' path} = trie.atPath (std.List.tail' path) item;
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

          merge = trees: {
            direct = trees |> std.List.flatMap ({ direct, ... }: direct);
            sub =
              trees
              |> std.List.flatMap ({ sub, ... }: sub |> std.Attrs.keys)
              |> std.List.unique
              |> std.Attrs.fromKeys (
                key: trees |> std.List.filterMap ({ sub, ... }: sub |> std.Attrs.get key) |> trie.merge
              );
          };

          extract =
            relativePath: node:
            (std.mirrorOf' node).slots
            |> std.Attrs.entries
            |> std.List.filterMap (
              { name, value }:
              let
                slotPath = relativePath ++ [ name ];
              in
              value ? metadata
              |> std.Bool.thenSome value.metadata
              |> std.Option.flatMap select
              |> std.Option.filter (std.cmp.ne false)
              |> std.Option.map (
                tagNode:
                std.Option.anyOf [
                  (node.${name} == std.merge.empty |> std.Bool.thenSome trie.empty)
                  (tagNode == true |> std.Bool.thenSome (trie.atPath slotPath node.${name}))
                ]
                |> std.Option.unwrapOr (trie.fromTagTrie node.${name} tagNode)
              )
              |> org.nixos.nix.eval.addErrorContext "while aggregating '${std.kernel.slot.renderPath slotPath}'"
            )
            |> trie.merge;

          walk =
            relativePath: node:
            [ (trie.extract relativePath node) ]
            ++ (
              (std.mirrorOf' node).slots
              |> std.Attrs.entries
              |> std.List.filterMap (
                { name, value }:
                value.child or false |> std.Bool.thenSome (trie.walk (relativePath ++ [ name ]) node.${name})
              )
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
                std.callable.withArguments { } (
                  { }:
                  combine keyPath items
                  |> org.nixos.nix.eval.addErrorContext "while materializing aggregate '${std.kernel.slot.renderPath keyPath}'"
                )
                // {
                  _items = items;
                }
              )
            );
        })
        |> (trie: node: node |> trie.walk std.List.empty |> trie.materialize std.List.empty)
      );

  documentsOf =
    std.document ''
      Extracts a JSON-safe documentation tree (`{ path; document; slots; children; }`) with paths relative to `node`.
    ''
    <| std.Function.fix (
      walk: relativePath: node:
      let
        mirror = std.mirrorOf' node;
      in
      {
        path = std.kernel.slot.renderPath relativePath;
        document = documentOfMetadata mirror.metadata;
        slots =
          mirror.slots
          |> std.Attrs.filterMap (
            slot: slot ? metadata |> std.Bool.thenSome slot.metadata |> std.Option.flatMap documentOfMetadata
          );
        children =
          mirror.slots
          |> std.Attrs.filter (slot: slot.child or false)
          |> std.Attrs.imap (name: _: walk (relativePath ++ [ name ]) node.${name})
          |> std.Attrs.filter (
            child:
            (child.document |> std.Value.lte std.Option.Some)
            || !std.Attrs.isEmpty child.slots
            || !std.Attrs.isEmpty child.children
          );
      }
    ) std.List.empty;
}
