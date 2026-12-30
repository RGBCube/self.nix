{ std, ... }:
{
  std.Lattice =
    std.doc ''
      Bounded lattice trait (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` Reducible views.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            L = self.target;
          in
          {
            spec- = std.test.Spec;

            cases.std.Lattice = {
              conforms = L |> std.test.implements std.Lattice;
              topBound =
                self.values
                |> std.test.forAll "std.Lattice.topBound" (
                  a: (a |> L.lte L.top) |> std.Bool.and (a |> L.meet L.top |> L.eq a)
                );
              bottomBound =
                self.values
                |> std.test.forAll "std.Lattice.bottomBound" (
                  a: (L.bottom |> L.lte a) |> std.Bool.and (a |> L.join L.bottom |> L.eq a)
                );
              reflexivity = self.values |> std.test.forAll "std.Lattice.reflexivity" (a: a |> L.lte a);
              orderConsistency =
                self.values
                |> std.test.forAllPairs "std.Lattice.orderConsistency" (
                  a: b:
                  let
                    le = a |> L.lte b;
                  in
                  (le |> std.cmp.eq (a |> L.meet b |> L.eq a))
                  |> std.Bool.and (le |> std.cmp.eq (a |> L.join b |> L.eq b))
                );
              meetComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.meetComm" (a: b: a |> L.meet b |> L.eq (b |> L.meet a));
              meetIdemp = self.values |> std.test.forAll "std.Lattice.meetIdemp" (a: a |> L.meet a |> L.eq a);
              meetAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.meetAssoc" (
                  a: b: c:
                  (a |> L.meet b) |> L.meet c |> L.eq (a |> L.meet (b |> L.meet c))
                );
              joinComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.joinComm" (a: b: a |> L.join b |> L.eq (b |> L.join a));
              joinIdemp = self.values |> std.test.forAll "std.Lattice.joinIdemp" (a: a |> L.join a |> L.eq a);
              joinAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.joinAssoc" (
                  a: b: c:
                  (a |> L.join b) |> L.join c |> L.eq (a |> L.join (b |> L.join c))
                );
              absorption =
                self.values
                |> std.test.forAllPairs "std.Lattice.absorption" (
                  a: b:
                  (a |> L.meet (a |> L.join b) |> L.eq a) |> std.Bool.and (a |> L.join (a |> L.meet b) |> L.eq a)
                );
            };
          }
        )
      )
      <| {
        top = std.Value.abstract std.Any;
        bottom = std.Value.abstract std.Any;
        lte = std.Value.abstract std.Callable;
        meet = std.Value.abstract std.Callable;
        join = std.Value.abstract std.Callable;

        gte = b: a: b |> self.lte a;
        eq = b: a: (a |> self.lte b) |> std.Bool.and (b |> self.lte a);
        meetAll = xs: xs |> std.List.fold self.top (acc: x: acc |> self.meet x);
        joinAll = xs: xs |> std.List.fold self.bottom (acc: x: acc |> self.join x);

        Meet =
          std.doc "Meet Reducible of `self` (`empty = top`, `append = meet`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.top;
              append = self.meet;
            }
          );

        Join =
          std.doc "Join Reducible of `self` (`empty = bottom`, `append = join`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.bottom;
              append = self.join;
            }
          );
      }
    );
}
