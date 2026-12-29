{ std, ... }:
{
  std.Alternative =
    std.doc ''
      Monoid on applicative functors (`applicative-`): `empty` + `alt` (`fa |> alt fb`), deriving `guard` and `choice`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            A = self.target;
          in
          {
            applicative- = std.test.specOf std.Applicative;

            cases.std.Alternative = {
              conforms = A |> std.test.implements std.Alternative;
              leftIdentity =
                self.values |> std.test.forAll "std.Alternative.leftIdentity" (x: (A.empty |> A.alt x) == x);
              rightIdentity =
                self.values |> std.test.forAll "std.Alternative.rightIdentity" (x: (x |> A.alt A.empty) == x);
              associativity =
                self.values
                |> std.test.forAllTriples "std.Alternative.associativity" (
                  a: b: c:
                  ((a |> A.alt b) |> A.alt c) == (a |> A.alt (b |> A.alt c))
                );
            };
          }
        )
      )
      <| {
        applicative- = std.Applicative;

        empty = std.Value.abstract std.Any;
        alt = std.Value.abstract std.Callable;

        guard = cond: if cond then self.pure std.Unit else self.empty;
        choice = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.alt x);
      }
    );
}
