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

        pure = std.Value.abstract std.Callable;
        apply = std.Value.abstract std.Callable;
        map = f: fa: self.pure f |> self.apply fa;

        lift2 =
          f: fa: fb:
          self.pure f |> self.apply fa |> self.apply fb;
        product = fb: fa: self.lift2 (fst: snd: { inherit fst snd; }) fa fb;
        keepLeft = fb: fa: self.lift2 std.Function.const fa fb;
        keepRight = fb: fa: self.lift2 (std.Function.const std.Function.id) fa fb;
      }
    );
}
