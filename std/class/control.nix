{ std, ... }:
{
  std.Applicable =
    std.doc ''
      Applicable producer trait (`producer-`): `pure` + `apply` (`ff |> apply fa`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            A = self.target;
          in
          {
            producer- = std.test.specOf std.Producer;
            x = std.Value.abstract std.Any;
            u = std.Value.abstract std.Any;
            v = std.Value.abstract std.Any;

            cases.std.Applicable = {
              conforms = A |> std.test.implements std.Applicable;
              identity =
                self.values
                |> std.test.forAll "std.Applicable.identity" (
                  w: (A.pure std.Function.id |> A.apply w) |> std.cmp.eq w
                );
              homomorphism =
                ((A.pure self.f |> A.apply (A.pure self.x)) |> std.cmp.eq (A.pure (self.f self.x))) |> std.test.ok;
              interchange =
                ((self.u |> A.apply (A.pure self.x)) |> std.cmp.eq (A.pure (fn: fn self.x) |> A.apply self.u))
                |> std.test.ok;
              composition =
                self.values
                |> std.test.forAll "std.Applicable.composition" (
                  w:
                  (
                    A.pure std.Function.compose
                    |> A.apply self.u
                    |> A.apply self.v
                    |> A.apply w
                  )
                  |> std.cmp.eq (self.u |> A.apply (self.v |> A.apply w))
                );
              producerConsistency =
                self.values
                |> std.test.forAll "std.Applicable.producerConsistency" (
                  w: (w |> A.map self.f) |> std.cmp.eq (A.pure self.f |> A.apply w)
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

  std.Fallback =
    std.doc ''
      Left-biased fallback on applicable producers (`applicable-`): `or` (`fa |> or fb`), deriving `firstOf`.
      Obeys Left Catch (`pure x |> or y == pure x`): a direct success short-circuits and keeps the left side.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            F = self.target;
          in
          {
            applicable- = std.test.specOf std.Applicable;

            cases.std.Fallback = {
              conforms = F |> std.test.implements std.Fallback;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Fallback.associativity" (
                  a: b: c:
                  ((a |> F.or b) |> F.or c) |> std.cmp.eq (a |> F.or (b |> F.or c))
                );
              distributivity =
                self.values
                |> std.test.forAllPairs "std.Fallback.distributivity" (
                  a: b:
                  ((a |> F.or b) |> F.map self.f) |> std.cmp.eq ((a |> F.map self.f) |> F.or (b |> F.map self.f))
                );
              leftCatch =
                self.values
                |> std.test.forAll "std.Fallback.leftCatch" (
                  y: (F.pure self.x |> F.or y) |> std.cmp.eq (F.pure self.x)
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
          |> std.Option.map (h: xs |> std.List.tail' |> std.List.fold h (acc: x: acc |> self.or x));
      }
    );

  std.FallbackEmpty =
    std.doc ''
      Left-biased fallback with an empty identity (`fallback-`): `empty` + `or` (`fa |> or fb`), deriving `guard` and `anyOf`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            A = self.target;
          in
          {
            fallback- = std.test.specOf std.Fallback;

            cases.std.FallbackEmpty = {
              conforms = A |> std.test.implements std.FallbackEmpty;
              leftIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftIdentity" (x: (A.empty |> A.or x) |> std.cmp.eq x);
              rightIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.rightIdentity" (x: (x |> A.or A.empty) |> std.cmp.eq x);
              leftZero =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftZero" (w: (A.empty |> A.apply w) |> std.cmp.eq A.empty);
              leftDistributivity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                  w:
                  ((self.u |> A.or self.v) |> A.apply w)
                  |> std.cmp.eq ((self.u |> A.apply w) |> A.or (self.v |> A.apply w))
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

  std.Chainable =
    std.doc ''
      Sequential chaining trait (`applicable-`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `apply`, `flatten`, `composeChain`, `pipeChain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            M = self.target;
          in
          {
            applicable- = std.test.specOf std.Applicable;
            bindF = std.Value.abstract std.Function;
            bindG = std.Value.abstract std.Function;

            cases.std.Chainable = {
              conforms = M |> std.test.implements std.Chainable;
              leftIdentity =
                ((M.pure self.x |> M.flatMap self.bindF) |> std.cmp.eq (self.bindF self.x)) |> std.test.ok;
              rightIdentity =
                self.values
                |> std.test.forAll "std.Chainable.rightIdentity" (m: (m |> M.flatMap M.pure) |> std.cmp.eq m);
              associativity =
                self.values
                |> std.test.forAll "std.Chainable.associativity" (
                  m:
                  ((m |> M.flatMap self.bindF) |> M.flatMap self.bindG)
                  |> std.cmp.eq (m |> M.flatMap (v: self.bindF v |> M.flatMap self.bindG))
                );
              chainDual =
                (
                  (M.composeChain self.bindG self.bindF self.x)
                  |> std.cmp.eq (M.pipeChain self.bindF self.bindG self.x)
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
}
