{ std, ... }:
{
  std.Applicative =
    std.doc ''
      Applicative functor trait (`functor-`): `pure` + `ap` (`ff |> ap fa`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.interfaceOf std.Functor
        |> std.Value.meet (
          std.Value.OpenStruct {
            pure = std.Callable;
            ap = std.Callable;
          }
        )
      )
      <| {
        functor- = std.Functor;

        pure = std.Callable;

        ap =
          std.test.law "applicative" (
            {
              values,
              f,
              x,
              u,
              v,
              ...
            }:
            {
              identity =
                values |> std.test.forAll "Applicative.identity" (w: (self.pure std.Function.id |> self.ap w) == w);
              homomorphism = ((self.pure f |> self.ap (self.pure x)) == self.pure (f x)) |> std.test.ok;
              interchange = ((u |> self.ap (self.pure x)) == (self.pure (fn: fn x) |> self.ap u)) |> std.test.ok;
              composition =
                values
                |> std.test.forAll "Applicative.composition" (
                  w:
                  (
                    self.pure std.Function.compose
                    |> self.ap u
                    |> self.ap v
                    |> self.ap w
                  ) == (u |> self.ap (v |> self.ap w))
                );
            }
          )
          <| std.Callable;

        map =
          std.test.law "applicative" (
            {
              values,
              f,
              ...
            }:
            {
              functorConsistency =
                values
                |> std.test.forAll "Applicative.functorConsistency" (w: (w |> self.map f) == (self.pure f |> self.ap w));
            }
          )
          <| (f: fa: self.pure f |> self.ap fa);

        lift2 =
          f: fa: fb:
          self.pure f |> self.ap fa |> self.ap fb;
        product = fb: fa: self.lift2 (fst: snd: { inherit fst snd; }) fa fb;
        keepLeft = fb: fa: self.lift2 std.Function.const fa fb;
        keepRight = fb: fa: self.lift2 (std.Function.const std.Function.id) fa fb;
      }
    );
}
