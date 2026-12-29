{ std, ... }:
{
  std.Eq =
    std.doc ''
      Equivalence relation trait (`eq`, deriving `ne`).
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          eq = std.Callable;
        }
      )
      <| {
        eq =
          std.test.law "eq" (
            { values, ... }:
            {
              reflexivity = values |> std.test.reflexive "Eq.reflexivity" self.eq;
              symmetry = values |> std.test.symmetric "Eq.symmetry" self.eq;
              transitivity = values |> std.test.transitive "Eq.transitivity" self.eq;
            }
          )
          <| std.Callable;

        ne =
          std.test.law "eq" (
            { values, ... }:
            {
              negation = values |> std.test.forAllPairs "Eq.negation" (a: b: (a |> self.ne b) == !(a |> self.eq b));
            }
          )
          <| (other: x: !(x |> self.eq other));
      }
    );
}
