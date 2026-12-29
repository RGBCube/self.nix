{ std, ... }:
{
  std.Bifunctor =
    std.doc ''
      Covariant bifunctor trait (`functor-`): `bimap` (`x |> bimap f g`), deriving `first`, `second`, and `map`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            B = self.target;
          in
          {
            functor- = std.test.specOf std.Functor;
            secondF = std.Value.abstract std.Callable;
            secondG = std.Value.abstract std.Callable;

            cases.std.Bifunctor = {
              conforms = B |> std.test.implements std.Bifunctor;
              identity =
                self.values
                |> std.test.forAll "std.Bifunctor.identity" (
                  v: (v |> B.bimap std.Function.id std.Function.id) == v
                );
              firstIdentity =
                self.values
                |> std.test.forAll "std.Bifunctor.firstIdentity" (v: (v |> B.first std.Function.id) == v);
              secondIdentity =
                self.values
                |> std.test.forAll "std.Bifunctor.secondIdentity" (v: (v |> B.second std.Function.id) == v);
              composition =
                self.values
                |> std.test.forAll "std.Bifunctor.composition" (
                  v:
                  (v |> B.bimap (std.Function.compose self.f self.g) (std.Function.compose self.secondF self.secondG))
                  == (v |> B.bimap self.g self.secondG |> B.bimap self.f self.secondF)
                );
              bimapConsistency =
                self.values
                |> std.test.forAll "std.Bifunctor.bimapConsistency" (
                  v: (v |> B.bimap self.f self.secondF) == (v |> B.first self.f |> B.second self.secondF)
                );
            };
          }
        )
      )
      <| {
        functor- = std.Functor;

        bimap = std.Value.abstract std.Callable;
        first = f: self.bimap f std.Function.id;
        second = g: self.bimap std.Function.id g;
        map = self.first;
      }
    );
}
