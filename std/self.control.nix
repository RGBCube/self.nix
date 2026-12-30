{ std, ... }:
{
  Applicable =
    std.document ''
      Applicable producer trait (`producer-`): `pure` + `apply` (`ff |> apply fa`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            producer- = (std.metadataOf std.Producer).std.test.spec;
            x = std.Value.abstract std.Any;
            u = std.Value.abstract std.Any;
            v = std.Value.abstract std.Any;

            cases.std.Applicable = {
              conforms = target |> std.test.implements std.Applicable;
              identity =
                self.values
                |> std.test.forAll "std.Applicable.identity" (
                  w: (target.pure std.Function.id |> target.apply w) |> std.cmp.eq w
                );
              homomorphism =
                (
                  (target.pure self.f |> target.apply (target.pure self.x))
                  |> std.cmp.eq (target.pure (self.f self.x))
                )
                |> std.test.ok;
              interchange =
                (
                  (self.u |> target.apply (target.pure self.x))
                  |> std.cmp.eq (target.pure (fn: fn self.x) |> target.apply self.u)
                )
                |> std.test.ok;
              composition =
                self.values
                |> std.test.forAll "std.Applicable.composition" (
                  w:
                  (
                    target.pure std.Function.compose
                    |> target.apply self.u
                    |> target.apply self.v
                    |> target.apply w
                  )
                  |> std.cmp.eq (self.u |> target.apply (self.v |> target.apply w))
                );
              producerConsistency =
                self.values
                |> std.test.forAll "std.Applicable.producerConsistency" (
                  w: (w |> target.map self.f) |> std.cmp.eq (target.pure self.f |> target.apply w)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;

        pure = std.Value.abstract std.Function;
        apply = std.Value.abstract std.Function;
        map = f: fa: self.pure f |> self.apply fa;

        lift2 =
          f: fa: fb:
          self.pure f |> self.apply fa |> self.apply fb;
        product = fb: fa: self.lift2 (fst: snd: { inherit fst snd; }) fa fb;
        keepLeft = fb: fa: self.lift2 std.Function.const fa fb;
        keepRight = fb: fa: self.lift2 (std.Function.const std.Function.id) fa fb;
      }
    );

  Fallback =
    std.document ''
      Left-biased fallback on applicable producers (`applicable-`): `or` (`fa |> or fb`), deriving `firstOf`.
      Obeys Left Catch (`pure x |> or y == pure x`): a direct success short-circuits and keeps the left side.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            applicable- = (std.metadataOf std.Applicable).std.test.spec;

            cases.std.Fallback = {
              conforms = target |> std.test.implements std.Fallback;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Fallback.associativity" (
                  a: b: c:
                  ((a |> target.or b) |> target.or c) |> std.cmp.eq (a |> target.or (b |> target.or c))
                );
              distributivity =
                self.values
                |> std.test.forAllPairs "std.Fallback.distributivity" (
                  a: b:
                  ((a |> target.or b) |> target.map self.f)
                  |> std.cmp.eq ((a |> target.map self.f) |> target.or (b |> target.map self.f))
                );
              leftCatch =
                self.values
                |> std.test.forAll "std.Fallback.leftCatch" (
                  y: (target.pure self.x |> target.or y) |> std.cmp.eq (target.pure self.x)
                );
            };
          }
        )
      )
      <| {
        applicable- = std.Applicable;

        or = std.Value.abstract std.Function;

        firstOf =
          xs:
          xs
          |> std.List.head
          |> std.Option.map (head: xs |> std.List.tail' |> std.List.fold head (acc: x: acc |> self.or x));
      }
    );

  FallbackEmpty =
    std.document ''
      Left-biased fallback with an empty identity (`fallback-`): `empty` + `or` (`fa |> or fb`), deriving `guard` and `anyOf`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            fallback- = (std.metadataOf std.Fallback).std.test.spec;

            cases.std.FallbackEmpty = {
              conforms = target |> std.test.implements std.FallbackEmpty;
              leftIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftIdentity" (
                  x: (target.empty |> target.or x) |> std.cmp.eq x
                );
              rightIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.rightIdentity" (
                  x: (x |> target.or target.empty) |> std.cmp.eq x
                );
              leftZero =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftZero" (
                  w: (target.empty |> target.apply w) |> std.cmp.eq target.empty
                );
              leftDistributivity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                  w:
                  ((self.u |> target.or self.v) |> target.apply w)
                  |> std.cmp.eq ((self.u |> target.apply w) |> target.or (self.v |> target.apply w))
                );
            };
          }
        )
      )
      <| {
        fallback- = std.Fallback;

        empty = std.Value.abstract std.Any;

        guard = cond: cond |> std.Bool.branch (self.pure std.Unit) self.empty;
        anyOf = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.or x);
      }
    );

  Chainable =
    std.document ''
      Sequential chaining trait (`applicable-`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `apply`, `flatten`, `composeChain`, `pipeChain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            applicable- = (std.metadataOf std.Applicable).std.test.spec;
            bindF = std.Value.abstract std.Function;
            bindG = std.Value.abstract std.Function;

            cases.std.Chainable = {
              conforms = target |> std.test.implements std.Chainable;
              leftIdentity =
                ((target.pure self.x |> target.flatMap self.bindF) |> std.cmp.eq (self.bindF self.x))
                |> std.test.ok;
              rightIdentity =
                self.values
                |> std.test.forAll "std.Chainable.rightIdentity" (
                  value: (value |> target.flatMap target.pure) |> std.cmp.eq value
                );
              associativity =
                self.values
                |> std.test.forAll "std.Chainable.associativity" (
                  value:
                  ((value |> target.flatMap self.bindF) |> target.flatMap self.bindG)
                  |> std.cmp.eq (value |> target.flatMap (inner: self.bindF inner |> target.flatMap self.bindG))
                );
              chainDual =
                (
                  (target.composeChain self.bindG self.bindF self.x)
                  |> std.cmp.eq (target.pipeChain self.bindF self.bindG self.x)
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        applicable- = std.Applicable;

        flatMap = std.Value.abstract std.Function;
        apply = ma: mf: mf |> self.flatMap (f: ma |> self.map f);
        flatten = mma: mma |> self.flatMap std.Function.id;
        composeChain =
          g: f: x:
          f x |> self.flatMap g;
        pipeChain =
          f: g: x:
          f x |> self.flatMap g;
      }
    );

  Id =
    std.document ''
      Transparent identity functor (`Chainable`, `Traversable`): no wrapper or effect (`pure`, `map`, `flatMap`, `fold`, `traverse`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        chainable- = (std.metadataOf std.Chainable).std.test.spec;
        traversable- = (std.metadataOf std.Traversable).std.test.spec;

        target = self;
        values = [
          (-2)
          0
          5
        ];
        x = 5;
        f = std.Integer.add 1;
        g = std.Integer.mul 2;
        u = std.Integer.add 10;
        v = std.Integer.mul 2;
        bindF = std.Integer.add 1;
        bindG = std.Integer.mul 2;
      }
      <| {
        chainable- = std.Chainable;
        traversable- = std.Traversable;

        pure = std.Function.id;
        map = transform: value: transform value;
        flatMap = transform: value: transform value;
        fold =
          initial: reducer: value:
          reducer initial value;
        traverse =
          _: transform: value:
          transform value;
      }
    );

  Const =
    std.document ''
      Constant functor (`Applicable`, `Traversable`) carrying a `Reducible` accumulator while ignoring value transformations (`std.Const reducible` or `std.Const.of reducible`, defaulting to `std.List`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        applicable- = (std.metadataOf std.Applicable).std.test.spec;
        traversable- = (std.metadataOf std.Traversable).std.test.spec;

        target = self;
        values = [
          [ ]
          [ 1 ]
          [
            2
            3
          ]
        ];
        x = 5;
        f = std.Integer.add 1;
        g = std.Integer.mul 2;
        u = [ 10 ];
        v = [ 20 ];

        cases = {
          sumReducible =
            let
              sumConst = self std.Integer.Sum;
            in
            (
              [
                1
                2
                3
              ]
              |> std.List.traverse sumConst std.Function.id
            )
            |> std.test.eq 6;
          firstReducible =
            let
              firstConst = self std.Option.First;
            in
            (
              [
                std.Option.None
                (std.Option.Some 7)
                (std.Option.Some 9)
              ]
              |> std.List.traverse firstConst std.Function.id
            )
            |> std.test.eq (std.Option.Some 7);
        };
      }
      <| {
        applicable- = std.Applicable;
        traversable- = std.Traversable;

        reducible = std.List;

        of = std.document "Constructs a `Const` applicable accumulating values via `reducible`." (
          reducible: self |> std.fork { inherit reducible; }
        );

        __functor = _: self.of;

        pure = _: self.reducible.empty;
        map = _: value: value;
        apply = right: left: left |> self.reducible.combine right;
        fold =
          initial: _: _:
          initial;
        traverse =
          applicable: _: value:
          applicable.pure value;
      }
    );
}
