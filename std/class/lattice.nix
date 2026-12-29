{ std, ... }:
{
  std.Lattice =
    std.doc ''
      Bounded lattice trait (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` monoid views.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          top = std.Any;
          bottom = std.Any;
          meet = std.Callable;
          join = std.Callable;
          lte = std.Callable;
        }
      )
      <| {
        top =
          std.test.law "lattice" (
            { values, ... }:
            {
              topBound =
                values
                |> std.test.forAll "Lattice.topBound" (
                  a: (a |> self.lte self.top) && (a |> self.meet self.top |> self.eq a)
                );
            }
          )
          <| std.Value.abstract;

        bottom =
          std.test.law "lattice" (
            { values, ... }:
            {
              bottomBound =
                values
                |> std.test.forAll "Lattice.bottomBound" (
                  a: (self.bottom |> self.lte a) && (a |> self.join self.bottom |> self.eq a)
                );
            }
          )
          <| std.Value.abstract;

        lte =
          std.test.law "lattice" (
            { values, ... }:
            {
              reflexivity = values |> std.test.reflexive "Lattice.reflexivity" self.lte;
              orderConsistency =
                values
                |> std.test.forAllPairs "Lattice.orderConsistency" (
                  a: b:
                  let
                    le = a |> self.lte b;
                  in
                  le == (a |> self.meet b |> self.eq a) && le == (a |> self.join b |> self.eq b)
                );
            }
          )
          <| std.Callable;

        meet =
          std.test.law "lattice" (
            { values, ... }:
            {
              meetComm =
                values
                |> std.test.forAllPairs "Lattice.meetComm" (a: b: a |> self.meet b |> self.eq (b |> self.meet a));
              meetIdemp = values |> std.test.forAll "Lattice.meetIdemp" (a: a |> self.meet a |> self.eq a);
              meetAssoc =
                values
                |> std.test.forAllTriples "Lattice.meetAssoc" (
                  a: b: c:
                  (a |> self.meet b) |> self.meet c |> self.eq (a |> self.meet (b |> self.meet c))
                );
              absorption =
                values
                |> std.test.forAllPairs "Lattice.absorption" (
                  a: b:
                  (a |> self.meet (a |> self.join b) |> self.eq a)
                  && (a |> self.join (a |> self.meet b) |> self.eq a)
                );
            }
          )
          <| std.Callable;

        join =
          std.test.law "lattice" (
            { values, ... }:
            {
              joinComm =
                values
                |> std.test.forAllPairs "Lattice.joinComm" (a: b: a |> self.join b |> self.eq (b |> self.join a));
              joinIdemp = values |> std.test.forAll "Lattice.joinIdemp" (a: a |> self.join a |> self.eq a);
              joinAssoc =
                values
                |> std.test.forAllTriples "Lattice.joinAssoc" (
                  a: b: c:
                  (a |> self.join b) |> self.join c |> self.eq (a |> self.join (b |> self.join c))
                );
            }
          )
          <| std.Callable;

        gte = b: a: b |> self.lte a;
        eq = b: a: (a |> self.lte b) && (b |> self.lte a);
        meetAll = xs: xs |> std.List.fold self.top (acc: x: acc |> self.meet x);
        joinAll = xs: xs |> std.List.fold self.bottom (acc: x: acc |> self.join x);

        Meet =
          std.doc "Meet Monoid of `self` (`empty = top`, `append = meet`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.top;
              append = self.meet;
            }
          );

        Join =
          std.doc "Join Monoid of `self` (`empty = bottom`, `append = join`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.bottom;
              append = self.join;
            }
          );
      }
    );
}
