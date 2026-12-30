{ std, ... }:
{
  std.Equatable =
    std.doc ''
      Equivalence relation trait (`eq`, deriving `ne` and `by`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Equatable = {
              conforms = self.target |> std.test.implements std.Equatable;
              reflexivity =
                self.values |> std.test.forAll "std.Equatable.reflexivity" (a: a |> self.target.eq a);
              symmetry =
                self.values
                |> std.test.forAllPairs "std.Equatable.symmetry" (
                  a: b: (a |> self.target.eq b) == (b |> self.target.eq a)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Equatable.transitivity" (
                  a: b: c:
                  !((a |> self.target.eq b) && (b |> self.target.eq c)) || (a |> self.target.eq c)
                );
              negation =
                self.values
                |> std.test.forAllPairs "std.Equatable.negation" (
                  a: b: (a |> self.target.ne b) == !(a |> self.target.eq b)
                );
            };
          }
        )
      )
      <| {
        eq = std.Value.abstract std.Callable;
        ne = other: x: x |> self.eq other |> std.Bool.not;
        by =
          key: eqDict:
          std.Equatable
          |> std.fork {
            eq = other: x: key x |> eqDict.eq (key other);
          };
      }
    );
}
