{ std, ... }:
{
  std.BiProducer =
    std.doc ''
      Two-output covariant trait (`producer-`): `mapBoth` (`x |> mapBoth f g`), deriving `mapFirst`, `mapSecond`, and `map`.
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
            producer- = std.test.specOf std.Producer;
            secondF = std.Value.abstract std.Callable;
            secondG = std.Value.abstract std.Callable;

            cases.std.BiProducer = {
              conforms = B |> std.test.implements std.BiProducer;
              identity =
                self.values
                |> std.test.forAll "std.BiProducer.identity" (
                  v: (v |> B.mapBoth std.Function.id std.Function.id) |> std.cmp.eq v
                );
              firstIdentity =
                self.values
                |> std.test.forAll "std.BiProducer.firstIdentity" (
                  v: (v |> B.mapFirst std.Function.id) |> std.cmp.eq v
                );
              secondIdentity =
                self.values
                |> std.test.forAll "std.BiProducer.secondIdentity" (
                  v: (v |> B.mapSecond std.Function.id) |> std.cmp.eq v
                );
              composition =
                self.values
                |> std.test.forAll "std.BiProducer.composition" (
                  v:
                  (
                    v |> B.mapBoth (std.Function.compose self.f self.g) (std.Function.compose self.secondF self.secondG)
                  )
                  |> std.cmp.eq (v |> B.mapBoth self.g self.secondG |> B.mapBoth self.f self.secondF)
                );
              mapBothConsistency =
                self.values
                |> std.test.forAll "std.BiProducer.mapBothConsistency" (
                  v:
                  (v |> B.mapBoth self.f self.secondF)
                  |> std.cmp.eq (v |> B.mapFirst self.f |> B.mapSecond self.secondF)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;

        mapBoth = std.Value.abstract std.Callable;
        mapFirst = f: self.mapBoth f std.Function.id;
        mapSecond = g: self.mapBoth std.Function.id g;
        map = self.mapFirst;
      }
    );
}
