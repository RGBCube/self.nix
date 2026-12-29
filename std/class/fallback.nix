{ std, ... }:
{
  std.Fallback =
    std.doc ''
      Associative fallback on producers (`producer-`): `or` (`fa |> or fb`), deriving `firstOf`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            F = self.target;
          in
          {
            producer- = std.test.specOf std.Producer;

            cases.std.Fallback = {
              conforms = F |> std.test.implements std.Fallback;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Fallback.associativity" (
                  a: b: c:
                  ((a |> F.or b) |> F.or c) == (a |> F.or (b |> F.or c))
                );
              distributivity =
                self.values
                |> std.test.forAllPairs "std.Fallback.distributivity" (
                  a: b:
                  ((a |> F.or b) |> F.map self.f) == ((a |> F.map self.f) |> F.or (b |> F.map self.f))
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;

        or = std.Value.abstract std.Callable;

        firstOf =
          xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            let
              h = std.List.head' xs;
              t = std.List.tail' xs;
            in
            std.Option.Some (t |> std.List.fold h (acc: x: acc |> self.or x));
      }
    );
}
