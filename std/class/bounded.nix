{ std, ... }:
{
  std.Bounded =
    std.doc ''
      Bounded totally-ordered trait (`orderable-`): `minBound` and `maxBound`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            B = self.target;
          in
          {
            orderable- = std.test.specOf std.Orderable;

            cases.std.Bounded = {
              conforms = B |> std.test.implements std.Bounded;
              minIsLeast =
                self.values |> std.test.forAll "std.Bounded.minIsLeast" (a: B.minBound |> B.lte a);
              maxIsGreatest =
                self.values |> std.test.forAll "std.Bounded.maxIsGreatest" (a: a |> B.lte B.maxBound);
              boundsOrdered = (B.minBound |> B.lte B.maxBound) |> std.test.ok;
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        minBound = std.Value.abstract std.Any;
        maxBound = std.Value.abstract std.Any;
      }
    );
}
