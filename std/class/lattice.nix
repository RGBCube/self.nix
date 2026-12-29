{ std, ... }:
{
  std.Lattice =
    std.doc ''
      Bounded lattice class (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` monoid views.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- = std.Value.OpenStruct {
          top = std.Any;
          bottom = std.Any;
          meet = std.Callable;
          join = std.Callable;
          lte = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving bounded lattice helpers and Meet/Join monoids."
          <| std.object (
            { self, std, ... }:
            {
              gte = std.order.early (b: a: b |> self.lte a);
              eq = std.order.early (b: a: (a |> self.lte b) && (b |> self.lte a));
              meetAll = std.order.early (xs: xs |> std.List.fold self.top (acc: x: acc |> self.meet x));
              joinAll = std.order.early (xs: xs |> std.List.fold self.bottom (acc: x: acc |> self.join x));
            }
          );

        Meet = std.doc "Constructs the meet Monoid (`empty = L.top`, `append = L.meet`) for lattice `L`." (
          L:
          let
            concat = std.List.fold L.top (acc: x: acc |> L.meet x);
          in
          {
            empty = L.top;
            append = L.meet;
            inherit concat;
            when = cond: x: if cond then x else L.top;
            times = n: x: std.List.repeat n x |> concat;
          }
        );

        Join =
          std.doc "Constructs the join Monoid (`empty = L.bottom`, `append = L.join`) for lattice `L`."
            (
              L:
              let
                concat = std.List.fold L.bottom (acc: x: acc |> L.join x);
              in
              {
                empty = L.bottom;
                append = L.join;
                inherit concat;
                when = cond: x: if cond then x else L.bottom;
                times = n: x: std.List.repeat n x |> concat;
              }
            );

        laws =
          std.doc
            "Bounded lattice laws (reflexivity, top/bottom bounds, commutativity, associativity, idempotence, absorption, order consistency)."
            (
              L: xs: {
                conforms = L |> std.test.implements self;
                reflexivity = xs |> std.test.forAll "Lattice.reflexivity" (a: a |> L.lte a);
                topBound =
                  xs |> std.test.forAll "Lattice.topBound" (a: (a |> L.lte L.top) && (a |> L.meet L.top |> L.eq a));
                bottomBound =
                  xs
                  |> std.test.forAll "Lattice.bottomBound" (
                    a: (L.bottom |> L.lte a) && (a |> L.join L.bottom |> L.eq a)
                  );
                meetComm =
                  xs |> std.test.forAllPairs "Lattice.meetComm" (a: b: a |> L.meet b |> L.eq (b |> L.meet a));
                joinComm =
                  xs |> std.test.forAllPairs "Lattice.joinComm" (a: b: a |> L.join b |> L.eq (b |> L.join a));
                meetIdemp = xs |> std.test.forAll "Lattice.meetIdemp" (a: a |> L.meet a |> L.eq a);
                joinIdemp = xs |> std.test.forAll "Lattice.joinIdemp" (a: a |> L.join a |> L.eq a);
                meetAssoc =
                  xs
                  |> std.test.forAllTriples "Lattice.meetAssoc" (
                    a: b: c:
                    (a |> L.meet b) |> L.meet c |> L.eq (a |> L.meet (b |> L.meet c))
                  );
                joinAssoc =
                  xs
                  |> std.test.forAllTriples "Lattice.joinAssoc" (
                    a: b: c:
                    (a |> L.join b) |> L.join c |> L.eq (a |> L.join (b |> L.join c))
                  );
                absorption =
                  xs
                  |> std.test.forAllPairs "Lattice.absorption" (
                    a: b: (a |> L.meet (a |> L.join b) |> L.eq a) && (a |> L.join (a |> L.meet b) |> L.eq a)
                  );
                orderConsistency =
                  xs
                  |> std.test.forAllPairs "Lattice.orderConsistency" (
                    a: b:
                    let
                      le = a |> L.lte b;
                    in
                    le == (a |> L.meet b |> L.eq a) && le == (a |> L.join b |> L.eq b)
                  );
              }
            );
      }
    );
}
