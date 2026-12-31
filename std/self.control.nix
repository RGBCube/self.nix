{ std }:
{
  Applicable =
    std.document ''
      Applicable producer trait (`producer-`): `pure` + `apply` (`wrappedFn |> apply wrapped`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          producer- = (std.metadataOf' std.Producer).std.test.spec;
          sample = std.Value.abstract std.Any;
          lifted1 = std.Value.abstract std.Any;
          lifted2 = std.Value.abstract std.Any;

          cases.std.Applicable = {
            conforms = self.target |> std.test.implements std.Applicable;
            identity =
              self.values
              |> std.test.forAll "std.Applicable.identity" (
                wrapped: (self.target.pure std.Function.id |> self.target.apply wrapped) |> std.cmp.eq wrapped
              );
            homomorphism =
              (
                (self.target.pure self.fn1 |> self.target.apply (self.target.pure self.sample))
                |> std.cmp.eq (self.target.pure (self.fn1 self.sample))
              )
              |> std.test.ok;
            interchange =
              (
                (self.lifted1 |> self.target.apply (self.target.pure self.sample))
                |> std.cmp.eq (self.target.pure (fn: fn self.sample) |> self.target.apply self.lifted1)
              )
              |> std.test.ok;
            composition =
              self.values
              |> std.test.forAll "std.Applicable.composition" (
                wrapped:
                (
                  self.target.pure std.Function.compose
                  |> self.target.apply self.lifted1
                  |> self.target.apply self.lifted2
                  |> self.target.apply wrapped
                )
                |> std.cmp.eq (self.lifted1 |> self.target.apply (self.lifted2 |> self.target.apply wrapped))
              );
            producerConsistency =
              self.values
              |> std.test.forAll "std.Applicable.producerConsistency" (
                wrapped:
                (wrapped |> self.target.map self.fn1)
                |> std.cmp.eq (self.target.pure self.fn1 |> self.target.apply wrapped)
              );
          };
        })
      )
      <| {
        producer- = std.Producer;

        pure = std.Value.abstract std.Function;
        apply = std.Value.abstract std.Function;
        map = fn: wrapped: self.pure fn |> self.apply wrapped;

        lift2 =
          fn: first: second:
          self.pure fn |> self.apply first |> self.apply second;
        product = second: first: self.lift2 (fst: snd: { inherit fst snd; }) first second;
        keepLeft = second: first: self.lift2 std.Function.const first second;
        keepRight = second: first: self.lift2 (std.Function.const std.Function.id) first second;
      }
    );

  Fallback =
    std.document ''
      Left-biased fallback on applicable producers (`applicable-`): `or` (`left |> or right`), deriving `firstOf`.
      Obeys Left Catch (`pure value |> or fallback == pure value`): a direct success short-circuits and keeps the left side.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          applicable- = (std.metadataOf' std.Applicable).std.test.spec;

          cases.std.Fallback = {
            conforms = self.target |> std.test.implements std.Fallback;
            associativity =
              self.values
              |> std.test.forAllTriples "std.Fallback.associativity" (
                first: second: third:
                ((first |> self.target.or second) |> self.target.or third)
                |> std.cmp.eq (first |> self.target.or (second |> self.target.or third))
              );
            distributivity =
              self.values
              |> std.test.forAllPairs "std.Fallback.distributivity" (
                left: right:
                ((left |> self.target.or right) |> self.target.map self.fn1)
                |> std.cmp.eq (
                  (left |> self.target.map self.fn1) |> self.target.or (right |> self.target.map self.fn1)
                )
              );
            leftCatch =
              self.values
              |> std.test.forAll "std.Fallback.leftCatch" (
                fallback:
                (self.target.pure self.sample |> self.target.or fallback)
                |> std.cmp.eq (self.target.pure self.sample)
              );
          };
        })
      )
      <| {
        applicable- = std.Applicable;

        or = std.Value.abstract std.Function;

        firstOf =
          list:
          list
          |> std.List.head
          |> std.Option.map (
            head: list |> std.List.tail' |> std.List.fold head (acc: value: acc |> self.or value)
          );
      }
    );

  FallbackEmpty =
    std.document ''
      Left-biased fallback with an empty identity (`fallback-`): `empty` + `or` (`left |> or right`), deriving `guard` and `anyOf`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          fallback- = (std.metadataOf' std.Fallback).std.test.spec;

          cases.std.FallbackEmpty = {
            conforms = self.target |> std.test.implements std.FallbackEmpty;
            leftIdentity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftIdentity" (
                value: (self.target.empty |> self.target.or value) |> std.cmp.eq value
              );
            rightIdentity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.rightIdentity" (
                value: (value |> self.target.or self.target.empty) |> std.cmp.eq value
              );
            leftZero =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftZero" (
                wrapped: (self.target.empty |> self.target.apply wrapped) |> std.cmp.eq self.target.empty
              );
            leftDistributivity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                wrapped:
                ((self.lifted1 |> self.target.or self.lifted2) |> self.target.apply wrapped)
                |> std.cmp.eq (
                  (self.lifted1 |> self.target.apply wrapped)
                  |> self.target.or (self.lifted2 |> self.target.apply wrapped)
                )
              );
          };
        })
      )
      <| {
        fallback- = std.Fallback;

        empty = std.Value.abstract std.Any;

        guard = cond: cond |> std.Bool.branch (self.pure std.Unit) self.empty;
        anyOf = list: list |> std.List.fold self.empty (acc: value: acc |> self.or value);
      }
    );

  Chainable =
    std.document ''
      Sequential chaining trait (`applicable-`): `pure` + `flatMap` (`wrapped |> flatMap fn`), deriving `apply`, `flatten`, `composeChain`, `pipeChain`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          applicable- = (std.metadataOf' std.Applicable).std.test.spec;
          bind1 = std.Value.abstract std.Function;
          bind2 = std.Value.abstract std.Function;

          cases.std.Chainable = {
            conforms = self.target |> std.test.implements std.Chainable;
            leftIdentity =
              (
                (self.target.pure self.sample |> self.target.flatMap self.bind1)
                |> std.cmp.eq (self.bind1 self.sample)
              )
              |> std.test.ok;
            rightIdentity =
              self.values
              |> std.test.forAll "std.Chainable.rightIdentity" (
                value: (value |> self.target.flatMap self.target.pure) |> std.cmp.eq value
              );
            associativity =
              self.values
              |> std.test.forAll "std.Chainable.associativity" (
                value:
                ((value |> self.target.flatMap self.bind1) |> self.target.flatMap self.bind2)
                |> std.cmp.eq (
                  value |> self.target.flatMap (inner: self.bind1 inner |> self.target.flatMap self.bind2)
                )
              );
            chainDual =
              (
                (self.target.composeChain self.bind2 self.bind1 self.sample)
                |> std.cmp.eq (self.target.pipeChain self.bind1 self.bind2 self.sample)
              )
              |> std.test.ok;
          };
        })
      )
      <| {
        applicable- = std.Applicable;

        flatMap = std.Value.abstract std.Function;
        apply = wrapped: wrappedFn: wrappedFn |> self.flatMap (fn: wrapped |> self.map fn);
        flatten = nested: nested |> self.flatMap std.Function.id;
        composeChain =
          outer: inner: value:
          inner value |> self.flatMap outer;
        pipeChain =
          first: second: value:
          first value |> self.flatMap second;
      }
    );

  Id =
    std.document ''
      Transparent identity functor (`Chainable`, `Traversable`): no wrapper or effect (`pure`, `map`, `flatMap`, `fold`, `traverse`).
    ''
    <| std.object (
      self:
      std.test.suite {
        chainable- = (std.metadataOf' std.Chainable).std.test.spec;
        traversable- = (std.metadataOf' std.Traversable).std.test.spec;

        target = self;
        values = [
          (-2)
          0
          5
        ];
        sample = 5;
        fn1 = std.Integer.add 1;
        fn2 = std.Integer.mul 2;
        lifted1 = std.Integer.add 10;
        lifted2 = std.Integer.mul 2;
        bind1 = std.Integer.add 1;
        bind2 = std.Integer.mul 2;
      }
      <| {
        chainable- = std.Chainable;
        traversable- = std.Traversable;

        pure = std.Function.id;
        map = transform: value: transform value;
        flatMap = transform: value: transform value;
        fold =
          init: reducer: value:
          reducer init value;
        traverse =
          _: transform: value:
          transform value;
      }
    );

  Const =
    std.document ''
      Constant functor (`Applicable`, `Traversable`) carrying a `Reducible` accumulator while ignoring value transformations (`std.Const reducible`, defaulting to `std.List`).
    ''
    <| std.object (
      self:
      std.test.suite {
        applicable- = (std.metadataOf' std.Applicable).std.test.spec;
        traversable- = (std.metadataOf' std.Traversable).std.test.spec;

        target = self;
        values = [
          [ ]
          [ 1 ]
          [
            2
            3
          ]
        ];
        sample = 5;
        fn1 = std.Integer.add 1;
        fn2 = std.Integer.mul 2;
        lifted1 = [ 10 ];
        lifted2 = [ 20 ];

        cases = {
          sumReducible =
            (
              [
                1
                2
                3
              ]
              |> std.List.traverse (self std.Integer.Sum) std.Function.id
            )
            |> std.test.eq 6;
          firstReducible =
            (
              [
                std.Option.None
                (std.Option.Some 7)
                (std.Option.Some 9)
              ]
              |> std.List.traverse (self std.Option.First) std.Function.id
            )
            |> std.test.eq (std.Option.Some 7);
        };
      }
      <|
        std.merge
          (std.callable (
            reducible:
            std.evaluate {
              const- = self;
              inherit reducible;
            }
          ))
          {
            applicable- = std.Applicable;
            traversable- = std.Traversable;

            reducible = std.List;

            pure = _: self.reducible.empty;
            map = _: value: value;
            apply = right: left: left |> self.reducible.combine right;
            fold =
              init: _: _:
              init;
            traverse =
              applicable: _: value:
              applicable.pure value;
          }
    );
}
