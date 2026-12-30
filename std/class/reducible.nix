{ std, ... }:
{
  std.Reducible =
    std.doc ''
      Combinable with identity (`combinable-`): `empty` + associative `append`, deriving `concat`, `when`, `times`, and `Dual`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            combinable- = std.test.specOf std.Combinable;

            cases.std.Reducible = {
              conforms = self.target |> std.test.implements std.Reducible;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Reducible.leftIdentity" (
                  x: (self.target.empty |> self.target.append x) |> std.cmp.eq x
                );
              rightIdentity =
                self.values
                |> std.test.forAll "std.Reducible.rightIdentity" (
                  x: (x |> self.target.append self.target.empty) |> std.cmp.eq x
                );
              concatConsistency =
                (
                  self.target.concat self.values
                  |> std.cmp.eq (self.values |> std.List.fold self.target.empty (acc: x: acc |> self.target.append x))
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        combinable- = std.Combinable;

        empty = std.Value.abstract std.Any;
        concat = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.append x);
        when = cond: x: cond |> std.Bool.branch x self.empty;
        times = n: x: std.List.repeat n x |> self.concat;

        Dual =
          std.doc "Dual Reducible of `self` with flipped `append` order."
          <| std.atom (
            std.Reducible
            |> std.fork {
              inherit (self) empty;
              append = b: a: b |> self.append a;
            }
          );
      }
    );
}
