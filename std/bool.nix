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
          branchTrue = (true |> self.branch "yes" "no") |> std.test.eq "yes";
          branchFalse = (false |> self.branch "yes" "no") |> std.test.eq "no";
          matchTrue = (true |> self.match { true = "yes"; false = throw "lazy"; }) |> std.test.eq "yes";
          matchFalse = (false |> self.match { true = throw "lazy"; false = "no"; }) |> std.test.eq "no";
          andOr = ((true |> self.and false) == false && (false |> self.or true) == true) |> std.test.ok;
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
        next = b: b |> self.not |> self.thenSome true;
        prev = b: b |> self.thenSome false;

        branch = std.doc "Pipe-last conditional (`cond |> Bool.branch consequence alternative`)." (
          consequence: alternative: cond:
          if cond then consequence else alternative
        );
        match = std.doc "Exhaustive named-arm conditional (`cond |> Bool.match { true = ...; false = ...; }`)." (
          { true, false }@cases:
          cond:
          cond |> self.branch cases."true" cases."false"
        );
        toString = std.doc "Converts a boolean to `\"true\"` or `\"false\"` (unlike Nix's `toString`)." (
          cond: cond |> self.branch "true" "false"
        );
        thenSome = value: cond: cond |> self.branch (std.Option.Some value) std.Option.None;
        thenString = s: cond: cond |> self.branch s "";
        thenList = value: cond: cond |> self.branch (std.List.pure value) std.List.empty;
        thenAttrs = attrs: cond: cond |> self.branch attrs { };

        meet = b: a: a && b;
        join = b: a: a || b;
        and = std.doc "Boolean conjunction (`a |> Bool.and b`, alias of `meet`)." (b: a: a |> self.meet b);
        or = std.doc "Boolean disjunction (`a |> Bool.or b`, alias of `join`)." (b: a: a |> self.join b);
        lte = b: a: a |> self.not |> self.or b;

        compare =
          other: x:
          x
          |> self.match {
            true =
              other
              |> self.match {
                true = std.Ordering.Equal;
                false = std.Ordering.Greater;
              };
            false =
              other
              |> self.match {
                true = std.Ordering.Less;
                false = std.Ordering.Equal;
              };
          };

        All = std.doc "Boolean conjunction Reducible (`empty = true`, `append = &&`)." <| self.Meet;
        Any = std.doc "Boolean disjunction Reducible (`empty = false`, `append = ||`)." <| self.Join;
      }
    );
}
