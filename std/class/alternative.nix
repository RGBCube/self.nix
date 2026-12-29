{ std, ... }:
{
  std.Alternative =
    std.doc ''
      Monoid on applicative functors (`applicative-`, `alt-`): `empty` + `alt` (`fa |> alt fb`), deriving `guard` and `choice`.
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
            alt- = std.test.specOf std.Alt;

            cases.std.Alternative = {
              conforms = A |> std.test.implements std.Alternative;
              leftIdentity =
                self.values |> std.test.forAll "std.Alternative.leftIdentity" (x: (A.empty |> A.alt x) == x);
              rightIdentity =
                self.values |> std.test.forAll "std.Alternative.rightIdentity" (x: (x |> A.alt A.empty) == x);
            };
          }
        )
      )
      <| {
        applicative- = std.Applicative;
        alt- = std.Alt;

        empty = std.Value.abstract std.Any;

        guard = cond: if cond then self.pure std.Unit else self.empty;
        choice = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.alt x);
      }
    );
}
