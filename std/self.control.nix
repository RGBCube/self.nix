{ std }:
{
  Applicable =
    std.document ''
      Applicable producer (`producer-`): `pure` + `apply` (`wrappedFn |> apply wrapped`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.alias [ "Applicative" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          producer- = std.test.of' std.Producer;
          sample = std.Contract.abstract std.Any;
          lifted1 = std.Contract.abstract std.Any;
          lifted2 = std.Contract.abstract std.Any;

          cases.std.Applicable = {
            implements = self.target |> std.test.implements std.Applicable;
            identity =
              self.values
              |> std.test.forAll "std.Applicable.identity" (
                wrapped: self.target.pure std.Function.id |> self.target.apply wrapped |> std.cmp.eq wrapped
              );
            homomorphism =
              self.target.pure self.fn1
              |> self.target.apply (self.target.pure self.sample)
              |> std.cmp.eq (self.target.pure (self.fn1 self.sample))
              |> std.test.ok;
            interchange =
              self.lifted1
              |> self.target.apply (self.target.pure self.sample)
              |> std.cmp.eq (self.target.pure (fn: fn self.sample) |> self.target.apply self.lifted1)
              |> std.test.ok;
            composition =
              self.values
              |> std.test.forAll "std.Applicable.composition" (
                wrapped:
                self.target.pure std.Function.compose
                |> self.target.apply self.lifted1
                |> self.target.apply self.lifted2
                |> self.target.apply wrapped
                |> std.cmp.eq (self.lifted1 |> self.target.apply (self.lifted2 |> self.target.apply wrapped))
              );
            producerConsistency =
              self.values
              |> std.test.forAll "std.Applicable.producerConsistency" (
                wrapped:
                wrapped
                |> self.target.map self.fn1
                |> std.cmp.eq (self.target.pure self.fn1 |> self.target.apply wrapped)
              );
          };
        })
      )
      <| {
        producer- = std.Producer;

        pure =
          std.alias [
            "return"
            "singleton"
          ]
          <| std.Contract.abstract std.Function;
        apply = std.Contract.abstract std.Function;
        map = fn: wrapped: self.pure fn |> self.apply wrapped;

        lift2 =
          std.alias [
            "liftA2"
            "zipWith"
          ]
          <| (
            fn: first: second:
            self.pure fn |> self.apply first |> self.apply second
          );
        product =
          std.alias [
            "zip"
            "cartesianProduct"
          ]
          <| (second: first: self.lift2 std.Tuple.pair first second);
        keepLeft = second: first: self.lift2 std.Function.const first second;
        keepRight =
          std.alias [ "and" ]
          <| (second: first: self.lift2 (std.Function.const std.Function.id) first second);
      }
    );

  Fallback =
    std.document ''
      Left-biased fallback on applicable producers (`applicable-`): `or` (`left |> or right`), deriving `firstOf`.
      Obeys Left Catch (`pure value |> or fallback == pure value`): a direct success short-circuits and keeps the left side.
    ''
    <| std.alias [ "Alt" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          applicable- = std.test.of' std.Applicable;

          cases.std.Fallback = {
            implements = self.target |> std.test.implements std.Fallback;
            associativity =
              self.values
              |> std.test.forAllTriples "std.Fallback.associativity" (
                first: second: third:
                first
                |> self.target.or second
                |> self.target.or third
                |> std.cmp.eq (first |> self.target.or (second |> self.target.or third))
              );
            distributivity =
              self.values
              |> std.test.forAllPairs "std.Fallback.distributivity" (
                left: right:
                left
                |> self.target.or right
                |> self.target.map self.fn1
                |> std.cmp.eq (
                  left |> self.target.map self.fn1 |> self.target.or (right |> self.target.map self.fn1)
                )
              );
            leftCatch =
              self.values
              |> std.test.forAll "std.Fallback.leftCatch" (
                fallback:
                self.target.pure self.sample |> self.target.or fallback |> std.cmp.eq (self.target.pure self.sample)
              );
          };
        })
      )
      <| {
        applicable- = std.Applicable;

        or =
          std.alias [
            "orElse"
            "alt"
          ]
          <| std.Contract.abstract std.Function;

        firstOf = std.List.reduce (acc: value: acc |> self.or value);
      }
    );

  FallbackEmpty =
    std.document ''
      Left-biased fallback with an empty identity (`fallback-`): `empty` + `or` (`left |> or right`), deriving `guard` and `anyOf`.
    ''
    <| std.alias [
      "Alternative"
      "Plus"
    ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          fallback- = std.test.of' std.Fallback;

          cases.std.FallbackEmpty = {
            implements = self.target |> std.test.implements std.FallbackEmpty;
            leftIdentity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftIdentity" (
                value: self.target.empty |> self.target.or value |> std.cmp.eq value
              );
            rightIdentity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.rightIdentity" (
                value: value |> self.target.or self.target.empty |> std.cmp.eq value
              );
            leftZero =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftZero" (
                wrapped: self.target.empty |> self.target.apply wrapped |> std.cmp.eq self.target.empty
              );
            leftDistributivity =
              self.values
              |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                wrapped:
                self.lifted1
                |> self.target.or self.lifted2
                |> self.target.apply wrapped
                |> std.cmp.eq (
                  self.lifted1
                  |> self.target.apply wrapped
                  |> self.target.or (self.lifted2 |> self.target.apply wrapped)
                )
              );
          };
        })
      )
      <| {
        fallback- = std.Fallback;

        empty = std.Contract.abstract std.Any;

        guard = cond: cond |> std.Bool.branch (self.pure std.Unit) self.empty;
        anyOf =
          std.alias [
            "asum"
            "firstSome"
          ]
          <| (list: list |> std.List.fold self.empty (acc: value: acc |> self.or value));
      }
    );

  Chainable =
    std.document ''
      Sequential chaining (`applicable-`): `pure` + `flatMap` (`wrapped |> flatMap fn`), deriving `apply`, `flatten`, `flatCompose`, `flatPipe`, `flatChain`.
    ''
    <| std.alias [ "Monad" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          applicable- = std.test.of' std.Applicable;
          bind1 = std.Contract.abstract std.Function;
          bind2 = std.Contract.abstract std.Function;

          cases.std.Chainable = {
            implements = self.target |> std.test.implements std.Chainable;
            leftIdentity =
              self.target.pure self.sample
              |> self.target.flatMap self.bind1
              |> std.cmp.eq (self.bind1 self.sample)
              |> std.test.ok;
            rightIdentity =
              self.values
              |> std.test.forAll "std.Chainable.rightIdentity" (
                value: value |> self.target.flatMap self.target.pure |> std.cmp.eq value
              );
            associativity =
              self.values
              |> std.test.forAll "std.Chainable.associativity" (
                value:
                value
                |> self.target.flatMap self.bind1
                |> self.target.flatMap self.bind2
                |> std.cmp.eq (
                  value |> self.target.flatMap (inner: self.bind1 inner |> self.target.flatMap self.bind2)
                )
              );
            flatPipeDual =
              self.target.flatCompose self.bind2 self.bind1 self.sample
              |> std.cmp.eq (self.target.flatPipe self.bind1 self.bind2 self.sample)
              |> std.test.ok;
            flatChainConsistency =
              self.sample
              |> self.target.flatChain [
                self.bind1
                self.bind2
              ]
              |> std.cmp.eq (self.target.flatPipe self.bind1 self.bind2 self.sample)
              |> std.test.ok;
          };
        })
      )
      <| {
        applicable- = std.Applicable;

        flatMap =
          std.alias [
            "andThen"
            "bind"
            "concatMap"
          ]
          <| std.Contract.abstract std.Function;
        apply = wrapped: wrappedFn: wrappedFn |> self.flatMap (fn: wrapped |> self.map fn);
        flatten =
          std.alias [
            "join"
            "concat"
            "concatLists"
          ]
          <| (nested: nested |> self.flatMap std.Function.id);
        flatCompose =
          std.alias [
            "composeChain"
            "composeKleisli"
          ]
          <| (
            outer: inner: value:
            inner value |> self.flatMap outer
          );
        flatPipe =
          std.alias [
            "pipeChain"
            "pipeKleisli"
          ]
          <| (
            first: second: value:
            first value |> self.flatMap second
          );
        flatChain =
          fns: value:
          fns |> std.List.fold (self.pure value) (acc: fn: acc |> self.flatMap fn);
      }
    );

  Id =
    std.document ''
      Transparent identity functor (`Chainable`, `Traversable`): no wrapper or effect (`pure`, `map`, `flatMap`, `fold`, `traverse`).
    ''
    <| std.define (
      self:
      std.test {
        chainable- = std.test.of' std.Chainable;
        traversable- = std.test.of' std.Traversable;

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
        map = std.Function.id;
        flatMap = std.Function.id;
        fold =
          init: reducer: value:
          reducer init value;
        traverse = std.Function.const std.Function.id;
      }
    );

  Const =
    std.document ''
      Constant functor (`Applicable`, `Traversable`) carrying a `Reducible` accumulator while ignoring value transformations (default `std.List`; call `std.Const.withReducible reducible` to specialize).
    ''
    <| std.define (
      self:
      std.test {
        applicable- = std.test.of' std.Applicable;
        traversable- = std.test.of' std.Traversable;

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
            [
              1
              2
              3
            ]
            |> std.List.traverse (self.withReducible std.Integer.Sum) std.Function.id
            |> std.test.eq 6;
          firstReducible =
            [
              std.Option.None
              (std.Option.Some 7)
              (std.Option.Some 9)
            ]
            |> std.List.traverse (self.withReducible std.Option.First) std.Function.id
            |> std.test.eq (std.Option.Some 7);
        };
      }
      <| {
        applicable- = std.Applicable;
        traversable- = std.Traversable;

        reducible = std.List;

        withReducible =
          std.document "Specializes `std.Const` to accumulate into `reducible`."
          <| (
            reducible:
            std.object {
              const- = self;
              inherit reducible;
            }
          );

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
