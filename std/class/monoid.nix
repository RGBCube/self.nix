{ std, ... }:
{
  std.Monoid =
    std.doc ''
      Monoid trait (`semigroup-`): `empty` + associative `append`, deriving `concat`, `when`, `times`, and `Dual`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            semigroup- = std.test.specOf std.Semigroup;

            cases.std.Monoid = {
              conforms = self.target |> std.test.implements std.Monoid;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Monoid.leftIdentity" (x: (self.target.empty |> self.target.append x) == x);
              rightIdentity =
                self.values
                |> std.test.forAll "std.Monoid.rightIdentity" (x: (x |> self.target.append self.target.empty) == x);
              concatConsistency =
                (
                  self.target.concat self.values
                  == (self.values |> std.List.fold self.target.empty (acc: x: acc |> self.target.append x))
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        semigroup- = std.Semigroup;

        empty = std.Value.abstract std.Any;
        concat = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.append x);
        when = cond: x: if cond then x else self.empty;
        times = n: x: std.List.repeat n x |> self.concat;

        Dual =
          std.doc "Dual Monoid of `self` with flipped `append` order."
          <| std.atom (
            std.Monoid
            |> std.fork {
              inherit (self) empty;
              append = b: a: b |> self.append a;
            }
          );
      }
    );
}
