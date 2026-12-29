{ std, ... }:
{
  std.Decoder =
    std.doc ''
      Serialization decoder trait (`decode'`, deriving `map`).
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
        decode' = std.Value.abstract std.Callable;
        map =
          f:
          std.Decoder
          |> std.fork {
            decode' = s: f (self.decode' s);
          };
      }
    );
}
