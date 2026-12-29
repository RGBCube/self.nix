{ std, ... }:
{
  std.Applicative =
    std.doc ''
      Applicative functor trait (`functor-`): `pure` + `ap` (`ff |> ap fa`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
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
            functor- = std.test.specOf std.Functor;
            x = std.Value.abstract std.Any;
            u = std.Value.abstract std.Any;
            v = std.Value.abstract std.Any;

            cases.std.Applicative = {
              conforms = A |> std.test.implements std.Applicative;
              identity =
                self.values
                |> std.test.forAll "std.Applicative.identity" (w: (A.pure std.Function.id |> A.ap w) == w);
              homomorphism = ((A.pure self.f |> A.ap (A.pure self.x)) == A.pure (self.f self.x)) |> std.test.ok;
              interchange =
                ((self.u |> A.ap (A.pure self.x)) == (A.pure (fn: fn self.x) |> A.ap self.u)) |> std.test.ok;
              composition =
                self.values
                |> std.test.forAll "std.Applicative.composition" (
                  w:
                  (A.pure std.Function.compose |> A.ap self.u |> A.ap self.v |> A.ap w)
                  == (self.u |> A.ap (self.v |> A.ap w))
                );
              functorConsistency =
                self.values
                |> std.test.forAll "std.Applicative.functorConsistency" (
                  w: (w |> A.map self.f) == (A.pure self.f |> A.ap w)
                );
            };
          }
        )
      )
      <| {
        functor- = std.Functor;

        pure = std.Value.abstract std.Callable;
        ap = std.Value.abstract std.Callable;
        map = f: fa: self.pure f |> self.ap fa;

        lift2 =
          f: fa: fb:
          self.pure f |> self.ap fa |> self.ap fb;
        product = fb: fa: self.lift2 (fst: snd: { inherit fst snd; }) fa fb;
        keepLeft = fb: fa: self.lift2 std.Function.const fa fb;
        keepRight = fb: fa: self.lift2 (std.Function.const std.Function.id) fa fb;
      }
    );
}
