{ std, ... }:
{
  std.Applicative =
    std.doc ''
      Applicative functor class (`⊑ std.Functor`): `pure` + `ap` (`ff |> ap fa`), deriving `map`, `lift2`, `product`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- =
          std.Functor
          |> std.Value.meet (
            std.Value.OpenStruct {
              pure = std.Callable;
              ap = std.Callable;
            }
          );

        Trait =
          std.doc "Self trait deriving Applicative combinators from `self.pure` and `self.ap`."
          <| std.object (
            { self, std, ... }:
            {
              functor- = std.Functor.Trait;

              map = std.order.early (f: fa: self.pure f |> self.ap fa);
              lift2 = std.order.early (
                f: fa: fb:
                self.pure f |> self.ap fa |> self.ap fb
              );
              product = std.order.early (fb: fa: self.lift2 (fst: snd: { inherit fst snd; }) fa fb);
              keepLeft = std.order.early (fb: fa: self.lift2 std.Function.const fa fb);
              keepRight = std.order.early (fb: fa: self.lift2 (std.Function.const std.Function.id) fa fb);
            }
          );

        laws =
          std.doc
            "Applicative laws (`Functor` laws + identity, homomorphism, interchange, composition, functor consistency)."
            (
              A:
              {
                values,
                f,
                g,
                x,
                u,
                v,
              }:
              std.Functor.laws A { inherit values f g; }
              // {
                conforms = A |> std.test.implements self;
                identity =
                  values |> std.test.forAll "Applicative.identity" (w: (A.pure std.Function.id |> A.ap w) == w);
                homomorphism = ((A.pure f |> A.ap (A.pure x)) == A.pure (f x)) |> std.test.ok;
                interchange = ((u |> A.ap (A.pure x)) == (A.pure (fn: fn x) |> A.ap u)) |> std.test.ok;
                composition =
                  values
                  |> std.test.forAll "Applicative.composition" (
                    w:
                    (
                      A.pure std.Function.compose
                      |> A.ap u
                      |> A.ap v
                      |> A.ap w
                    ) == (u |> A.ap (v |> A.ap w))
                  );
                functorConsistency =
                  values
                  |> std.test.forAll "Applicative.functorConsistency" (w: (w |> A.map f) == (A.pure f |> A.ap w));
              }
            );
      }
    );
}
