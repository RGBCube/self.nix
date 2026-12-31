{ std }:
{
  Encoder =
    std.document ''
      Serialization encoder (`encode`, deriving `mapInput`).
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Encoder = {
            implements = self.target |> std.test.implements std.Encoder;
          };
        })
      )
      <| {
        encode = std.Contract.abstract std.Function;
        mapInput =
          std.alias [ "preMap" ]
          <| (
            fn:
            std.object {
              encoder- = std.Encoder;
              encode = value: fn value |> self.encode;
            }
          );
      }
    );

  Decoder =
    std.document ''
      Serialization decoder (`decode'`, deriving `mapOutput`).
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Decoder = {
            implements = self.target |> std.test.implements std.Decoder;
          };
        })
      )
      <| {
        decode' = std.Contract.abstract std.Function;
        mapOutput =
          std.alias [ "postMap" ]
          <| (
            fn:
            std.object {
              decoder- = std.Decoder;
              decode' = encoded: encoded |> self.decode' |> fn;
            }
          );
      }
    );

  Codec =
    std.document ''
      Serialization codec (`encoder-`, `decoder-`): `encode` + `decode'`, deriving `roundtrip` and `asIso`.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          encoder- = std.test.of' std.Encoder;
          decoder- = std.test.of' std.Decoder;

          cases.std.Codec = {
            implements = self.target |> std.test.implements std.Codec;
            roundtrip =
              self.values
              |> std.test.forAll "std.Codec.roundtrip" (value: (value |> self.target.roundtrip) == value);
            asIso =
              self.values
              |> std.test.forAll "std.Codec.asIso" (
                value: (value |> self.target.asIso.from |> self.target.asIso.to) == value
              );
          };
        })
      )
      <| {
        encoder- = std.Encoder;
        decoder- = std.Decoder;

        roundtrip = value: value |> self.encode |> self.decode';

        asIso = std.atom (std.Optic.Iso self.decode' self.encode);
      }
    );
}
