{ std, ... }:
{
  std.Codec =
    std.doc ''
      Serialization codec trait (`encode` + `decode'`), deriving `roundtrip`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        encode =
          std.test.law "codec" (
            { values, ... }:
            {
              roundtrip = values |> std.test.roundtrip "Codec.roundtrip" self.encode self.decode';
            }
          )
          <| std.Value.abstract std.Callable;

        decode' = std.Value.abstract std.Callable;

        roundtrip = value: value |> self.encode |> self.decode';
      }
    );
}
