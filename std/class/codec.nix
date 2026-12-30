{ std, ... }:
{
  std.Encoder =
    std.doc ''
      Serialization encoder trait (`encode`, deriving `preMap`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Encoder = {
              conforms = self.target |> std.test.implements std.Encoder;
            };
          }
        )
      )
      <| {
        encode = std.Value.abstract std.Function;
        preMap =
          f:
          std.Encoder
          |> std.fork {
            encode = x: f x |> self.encode;
          };
      }
    );

  std.Decoder =
    std.doc ''
      Serialization decoder trait (`decode'`, deriving `postMap`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Decoder = {
              conforms = self.target |> std.test.implements std.Decoder;
            };
          }
        )
      )
      <| {
        decode' = std.Value.abstract std.Function;
        postMap =
          f:
          std.Decoder
          |> std.fork {
            decode' = s: s |> self.decode' |> f;
          };
      }
    );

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
                self.values |> std.test.forAll "std.Codec.roundtrip" (x: (x |> self.target.roundtrip) == x);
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
