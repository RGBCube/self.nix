{ std, ... }:
{
  Encoder =
    std.document ''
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

  Decoder =
    std.document ''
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

  Codec =
    std.document ''
      Serialization codec trait (`encoder-`, `decoder-`): `encode` + `decode'`, deriving `roundtrip` and `asIso`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            encoder- = (std.metadataOf std.Encoder).std.test.spec;
            decoder- = (std.metadataOf std.Decoder).std.test.spec;

            cases.std.Codec = {
              conforms = self.target |> std.test.implements std.Codec;
              roundtrip =
                self.values
                |> std.test.forAll "std.Codec.roundtrip" (value: (value |> self.target.roundtrip) == value);
              asIso =
                self.values
                |> std.test.forAll "std.Codec.asIso" (
                  value: (value |> self.target.asIso.from |> self.target.asIso.to) == value
                );
            };
          }
        )
      )
      <| {
        encoder- = std.Encoder;
        decoder- = std.Decoder;

        roundtrip = value: value |> self.encode |> self.decode';

        asIso = std.atom (std.Optic.Iso self.decode' self.encode);
      }
    );
}
