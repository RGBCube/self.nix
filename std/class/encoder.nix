{ std, ... }:
{
  std.Encoder =
    std.doc ''
      Serialization encoder trait (`encode`, deriving `mapInput`).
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
        encode = std.Value.abstract std.Callable;
        mapInput =
          f:
          std.Encoder
          |> std.fork {
            encode = x: self.encode (f x);
          };
      }
    );
}
