{ std, ... }:
{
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
        decode' = std.Value.abstract std.Callable;
        postMap =
          f:
          std.Decoder
          |> std.fork {
            decode' = s: s |> self.decode' |> f;
          };
      }
    );
}
