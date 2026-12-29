{ std, ... }:
{
  std.Codec =
    std.doc ''
      Serialization codec trait (`encode` + `decode'`), deriving `roundtrip`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Codec = {
              conforms = self.target |> std.test.implements std.Codec;
              roundtrip =
                self.values
                |> std.test.forAll "std.Codec.roundtrip" (x: (x |> self.target.roundtrip) == x);
            };
          }
        )
      )
      <| {
        encode = std.Value.abstract std.Callable;
        decode' = std.Value.abstract std.Callable;
        roundtrip = value: value |> self.encode |> self.decode';
      }
    );
}
