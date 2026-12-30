{ std, org }:
let
  documentOfMetadata =
    metadata:
    (metadata ? org.markdown.documentation) |> std.Bool.thenSome metadata.org.markdown.documentation;
  renderRelativePath = path: "." + (path |> std.String.join ".");
  documentBoot = text: {
    __self = "metadata";
    metadata.org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    value = {
      __self = "resend";
      fn = prev: prev;
    };
  };
in
{
  object = documentBoot "Marks a lambda (`self: ...`) as a Self object definition.";
  module = documentBoot "Marks a root-scoped lambda (`{ std, ... }: ...`) as a Self module definition.";
  resend = documentBoot "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition.";
  metadata = documentBoot "Attaches a Self metadata definition (evaluated into the object/slot mirror's `.metadata` Self tree) to any value or Self object.";
  document = documentBoot "Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object.";
  isObject = documentBoot "Returns whether `value` is an evaluated Self object (carries a valid sealed `__mirror`).";
  isAtom =
    std.test.suite {
      taggedIsAtom = (std.Option.None |> std.isAtom) |> std.test.ok;
      objectIsAtom = (std.Option |> std.isAtom) |> std.test.ok;
      plainAttrsNotAtom = !({ a = 1; } |> std.isAtom) |> std.test.ok;
    }
    <| documentBoot "Returns whether `value` matches any implicit atom predicate (`std.atom.implicit`).";
  mirrorOf = documentBoot "Returns the local Self mirror (`Option { metadata; slots; }`) of `value` (`None` for non-objects).";
  mirrorOf' = documentBoot "Returns the local Self mirror (`{ metadata; slots; }`) of an object, throwing on non-objects.";
  metadataOf = documentBoot "Returns the metadata Self object (`Option Object`) of `value` (`None` for non-objects).";
  metadataOf' = documentBoot "Returns the metadata Self object of an object, throwing on non-objects.";
  evaluate = documentBoot "Evaluates a standalone local Self root object from `definition` (zero implicit globals).";
  when = documentBoot "Conditional definition (`std.merge.empty` when false, the monoid identity).";
  throwIf =
    std.test.suite {
      falseReturnsValue = (42 |> std.throwIf false "boom") |> std.test.eq 42;
      trueThrows = std.test.throws (42 |> std.throwIf true "boom");
    }
    <| documentBoot "Returns `value` unchanged when `cond` is false, or throws `message` when true (`value |> std.throwIf cond message`).";

  throwIfNot =
    std.document "Returns `value` unchanged when `cond` is true, or throws `message` when false (`value |> std.throwIfNot cond message`)."
    <| std.test.suite {
      trueReturnsValue = (42 |> std.throwIfNot true "boom") |> std.test.eq 42;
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
      returnsSecond = (42 |> std.seq 1) |> std.test.eq 42;
      fitsFunction = std.seq |> std.test.fits std.Function;
      deepForcesNested = std.test.throws (42 |> std.seq.deep { inner = throw "deep"; });
      deepReturnsSecond = (42 |> std.seq.deep { inner = 1; }) |> std.test.eq 42;
    }
    <| (
      std.callable builtins.seq
      // {
        deep = std.document "Forces `forced` deeply (`builtins.deepSeq`) before returning `value` (`value |> std.seq.deep forced`)." builtins.deepSeq;
      }
    );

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
        empty = std.atom std.kernel.expr.empty;
        combine = std.kernel.expr.merge;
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
                    tagNode
                    |> std.Attrs.keys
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
              (std.mirrorOf' node).slots
              |> std.Attrs.entries
              |> std.List.filterMap (
                { name, value }:
                let
                  slotPath = relativePath ++ [ name ];
                in
                (
                  (value ? metadata)
                  |> std.Bool.thenSome value.metadata
                  |> std.Option.flatMap select
                  |> std.Option.filter (std.cmp.ne false)
                  |> std.Option.map (
                    tagNode:
                    let
                      item = node.${name};
                    in
                    if item == std.merge.empty then
                      trie.empty
                    else if tagNode == true then
                      trie.atPath slotPath item
                    else
                      trie.fromTagTrie item tagNode
                  )
                )
                |> org.nixos.nix.eval.addErrorContext "while aggregating '${renderRelativePath slotPath}'"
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
                  (value.child or false) |> std.Bool.thenSome (trie.walk (relativePath ++ [ name ]) node.${name})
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
                  std.callable (
                    { }:
                    combine keyPath items
                    |> org.nixos.nix.eval.addErrorContext "while materializing aggregate '${renderRelativePath keyPath}'"
                  )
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
            mirror = std.mirrorOf' node;
            document = documentOfMetadata mirror.metadata;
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
            slots =
              mirror.slots
              |> std.Attrs.filterMap (
                slot: (slot ? metadata) |> std.Bool.thenSome slot.metadata |> std.Option.flatMap documentOfMetadata
              );
          in
          {
            path = renderRelativePath relativePath;
            inherit document slots children;
          };
      in
      walk std.List.empty
    );
}
