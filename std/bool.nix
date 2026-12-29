{ std, ... }:
{
  std.Bool =
    std.doc ''
      Boolean type (`Lattice`, `Ord`, `All`/`Any` Monoids) and pipe-last helpers (`not`, `and`, `or`, `implies`, `toString`, `thenSome`, `thenString`, `thenList`, `thenAttrs`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = {
          lattice = std.Lattice.laws self [
            false
            true
          ];
          ord = std.Ord.laws self [
            false
            true
          ];
          allMonoid = std.Monoid.laws self.All [
            false
            true
          ];
          anyMonoid = std.Monoid.laws self.Any [
            false
            true
          ];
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
        lattice- = std.Lattice.Trait;
        ord-- = std.Ord.Trait;

        and = b: a: a && b;
        or = b: a: a || b;
        implies = b: a: !a || b;

        top = true;
        bottom = false;
        meet = self.and;
        join = self.or;
        lte = self.implies;

        compare =
          other: x:
          if x == other then
            std.Ordering.Equal
          else if !x then
            std.Ordering.Less
          else
            std.Ordering.Greater;

        All =
          std.doc "Boolean conjunction Monoid (`empty = true`, `append = &&`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
              empty = true;
              append = b: a: a && b;
            }
          );

        Any =
          std.doc "Boolean disjunction Monoid (`empty = false`, `append = ||`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
              empty = false;
              append = b: a: a || b;
            }
          );
      }
    );
}
