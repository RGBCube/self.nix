{ std, ... }:
{
  std.Codec =
    std.doc ''
      Serialization codec trait (`encoder-`, `decoder-`): `encode` + `decode'`, deriving `roundtrip`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            encoder- = std.test.specOf std.Encoder;
            decoder- = std.test.specOf std.Decoder;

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
        encoder- = std.Encoder;
        decoder- = std.Decoder;

        roundtrip = value: value |> self.encode |> self.decode';
      }
    );
}
