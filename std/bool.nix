{ std, ... }:
{
  std.Bool =
    std.doc ''
      Boolean value (`Lattice`, `Bounded`, `Steppable`, `Orderable`, `All`/`Any` Reducibles) and pipe-last helpers (`not`, `toString`, `thenSome`, `thenString`, `thenList`, `thenAttrs`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        lattice- = std.test.specOf std.Lattice;
        bounded- = std.test.specOf std.Bounded;
        steppable- = std.test.specOf std.Steppable;
        target = self;
        values = [
          false
          true
        ];

        cases = {
          allReducible = {
            reducible- = std.test.specOf std.Reducible;
            target = self.All;
            values = [
              false
              true
            ];
          };
          anyReducible = {
            reducible- = std.test.specOf std.Reducible;
            target = self.Any;
            values = [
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
          stepRange =
            (self.minBound |> self.range self.maxBound)
            |> std.test.eq [
              false
              true
            ];
        };
      }
      <| {
        value- = std.Value.Atom "std.Bool";
        lattice- = std.Lattice;
        bounded- = std.Bounded;
        steppable- = std.Steppable;

        # Explicitly disambiguate overlapping Lattice/Orderable ops via directed resend:
        eq = self.bounded-.eq;
        gte = self.bounded-.gte;

        top = true;
        bottom = false;
        minBound = false;
        maxBound = true;
        next = b: if !b then std.Option.Some true else std.Option.None;
        prev = b: if b then std.Option.Some false else std.Option.None;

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

        All = std.doc "Boolean conjunction Reducible (`empty = true`, `append = &&`)." <| self.Meet;
        Any = std.doc "Boolean disjunction Reducible (`empty = false`, `append = ||`)." <| self.Join;
      }
    );
}
