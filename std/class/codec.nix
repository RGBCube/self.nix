{ std, ... }:
{
  std.Codec =
    std.doc ''
      Serialization codec class (`encode` + `decode'`), deriving `roundtrip`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- = std.Value.OpenStruct {
          encode = std.Callable;
          decode' = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `roundtrip` from `self.encode` and `self.decode'`."
          <| std.object (
            { self, std, ... }:
            {
              roundtrip = std.order.early (value: value |> self.encode |> self.decode');
            }
          );

        laws = std.doc "Codec roundtrip laws (conformance, `decode' (encode x) == x`)." (
          C: xs: {
            conforms = C |> std.test.implements self;
            roundtrip = xs |> std.test.forAll "Codec.roundtrip" (x: (x |> C.roundtrip) == x);
          }
        );
      }
    );
}
