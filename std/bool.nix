{ std, ... }:
{
  std.Bool =
    std.doc ''
      Boolean value (`Lattice`, `Ord`, `All`/`Any` Monoids) and pipe-last helpers (`not`, `toString`, `thenSome`, `thenString`, `thenList`, `thenAttrs`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws =
          let
            fixture = {
              values = [
                false
                true
              ];
            };
          in
          {
            lattice = std.test.laws std.Lattice self fixture;
            ord = std.test.laws std.Ord self fixture;
            allMonoid = std.test.laws std.Monoid self.All fixture;
            anyMonoid = std.test.laws std.Monoid self.Any fixture;
          };
        toStringTrue = (true |> self.toString) |> std.test.eq "true";
        toStringFalse = (false |> self.toString) |> std.test.eq "false";
        thenStringTrue = (true |> self.thenString "hi") |> std.test.eq "hi";
        thenStringFalse = (false |> self.thenString "hi") |> std.test.eq "";
        thenSome = (true |> self.thenSome 7) |> std.test.eq (std.Option.Some 7);
        thenList = (false |> self.thenList 7) |> std.test.eq std.List.empty;
        thenAttrs = (true |> self.thenAttrs { a = 1; }) |> std.test.eq { a = 1; };
      }
      <| {
        value- = std.Value.Atom "std.Bool";
        lattice- = std.Lattice;
        ord- = std.Ord;

        # Explicitly disambiguate overlapping Lattice/Ord ops via directed resend:
        eq = self.ord-.eq;
        gte = self.ord-.gte;

        top = true;
        bottom = false;
        meet = b: a: a && b;
        join = b: a: a || b;
        lte = b: a: !a || b;

        compare =
          other: x:
          if x == other then
            std.Ordering.Equal
          else if !x then
            std.Ordering.Less
          else
            std.Ordering.Greater;

        All = std.doc "Boolean conjunction Monoid (`empty = true`, `append = &&`)." <| self.Meet;
        Any = std.doc "Boolean disjunction Monoid (`empty = false`, `append = ||`)." <| self.Join;
      }
    );
}
