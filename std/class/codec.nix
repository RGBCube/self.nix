{ std, ... }:
{
  std.Codec =
    std.doc ''
      Serialization codec trait (`encode` + `decode'`), deriving `roundtrip`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          encode = std.Callable;
          decode' = std.Callable;
        }
      )
      <| {
        encode =
          std.test.law "codec" (
            { values, ... }:
            {
              roundtrip = values |> std.test.roundtrip "Codec.roundtrip" self.encode self.decode';
            }
          )
          <| std.Callable;

        decode' = std.Callable;

        roundtrip = value: value |> self.encode |> self.decode';
      }
    );
}
