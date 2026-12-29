{ std, ... }:
{
  std.Applicative =
    std.doc ''
      Applicative functor class (`⊑ std.Functor`): `pure` + `ap` (`ff |> ap fa`), deriving `map`, `zipWith`, `zip`, `lift2`, `keepLeft`, `keepRight`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        type- =
          std.Functor
          |> std.Type.unify (
            std.Type.OpenStruct {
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
              zipWith = std.order.early (
                f: fb: fa:
                self.pure f |> self.ap fa |> self.ap fb
              );
              zip = std.order.early (fb: fa: fa |> self.zipWith (fst: snd: { inherit fst snd; }) fb);
              lift2 = std.order.early (
                f: fa: fb:
                self.pure f |> self.ap fa |> self.ap fb
              );
              keepLeft = std.order.early (fb: fa: fa |> self.zipWith std.trivial.const fb);
              keepRight = std.order.early (fb: fa: fa |> self.zipWith (std.trivial.const std.trivial.id) fb);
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
                  values |> std.test.forAll "Applicative.identity" (w: (A.pure std.trivial.id |> A.ap w) == w);
                homomorphism = ((A.pure f |> A.ap (A.pure x)) == A.pure (f x)) |> std.test.ok;
                interchange = ((u |> A.ap (A.pure x)) == (A.pure (fn: fn x) |> A.ap u)) |> std.test.ok;
                composition =
                  values
                  |> std.test.forAll "Applicative.composition" (
                    w:
                    (
                      A.pure std.trivial.compose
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
