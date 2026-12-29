{ std, ... }:
{
  std.Eq =
    std.doc ''
      Equivalence relation trait (`eq`, deriving `ne`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Eq = {
              conforms = self.target |> std.test.implements std.Eq;
              reflexivity = self.values |> std.test.forAll "std.Eq.reflexivity" (a: a |> self.target.eq a);
              symmetry =
                self.values
                |> std.test.forAllPairs "std.Eq.symmetry" (a: b: (a |> self.target.eq b) == (b |> self.target.eq a));
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Eq.transitivity" (
                  a: b: c:
                  !((a |> self.target.eq b) && (b |> self.target.eq c)) || (a |> self.target.eq c)
                );
              negation =
                self.values
                |> std.test.forAllPairs "std.Eq.negation" (
                  a: b: (a |> self.target.ne b) == !(a |> self.target.eq b)
                );
            };
          }
        )
      )
      <| {
        eq = std.Value.abstract std.Callable;
        ne = other: x: !(x |> self.eq other);
      }
    );
}
