{ std, ... }:
{
  std.Ordering =
    std.doc ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Monoid` (`Equal` is identity).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = std.Monoid.laws self [
          self.Less
          self.Equal
          self.Greater
        ];
        invert = self.invert self.Less |> std.test.eq self.Greater;
        lexicographic =
          (self.concat [
            self.Equal
            self.Less
            self.Greater
          ])
          |> std.test.eq self.Less;
      }
      <| {
        variant- = std.Value.Variant { inherit (self) Less Equal Greater; };
        monoid- = std.Monoid.Trait;

        Less = std.Value.Unit "std.Ordering.Less";
        Equal = std.Value.Unit "std.Ordering.Equal";
        Greater = std.Value.Unit "std.Ordering.Greater";

        empty = self.Equal;
        append = b: a: if a == self.Equal then b else a;

        invert = self.match {
          Less = std.Function.const self.Greater;
          Equal = std.Function.const self.Equal;
          Greater = std.Function.const self.Less;
        };

        toInt = self.match {
          Less = std.Function.const (-1);
          Equal = std.Function.const 0;
          Greater = std.Function.const 1;
        };

        fromCmp =
          other: x:
          if x < other then
            self.Less
          else if x > other then
            self.Greater
          else
            self.Equal;
      }
    );

  std.Ord =
    std.doc ''
      Total ordering class (`⊑ std.Eq`), minimal definition `compare` (`a |> compare b -> Ordering`), deriving `eq`, `ne`, `lt`, `lte`, `gt`, `gte`, `min`, `max`, `clamp`, `sort`, `isSorted`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- =
          std.Eq
          |> std.Value.meet (
            std.Value.OpenStruct {
              compare = std.Callable;
            }
          );

        Trait =
          std.doc "Self trait deriving all relational ops and sorting from `self.compare`."
          <| std.object (
            { self, std, ... }:
            {
              eq- = std.Eq.Trait;

              eq = std.order.early (other: x: (x |> self.compare other) == std.Ordering.Equal);
              lt = std.order.early (other: x: (x |> self.compare other) == std.Ordering.Less);
              lte = std.order.early (other: x: (x |> self.compare other) != std.Ordering.Greater);
              gt = std.order.early (other: x: (x |> self.compare other) == std.Ordering.Greater);
              gte = std.order.early (other: x: (x |> self.compare other) != std.Ordering.Less);
              min = std.order.early (other: x: if x |> self.lte other then x else other);
              max = std.order.early (other: x: if x |> self.gte other then x else other);
              clamp = std.order.early (
                lo: hi: x:
                x |> self.max lo |> self.min hi
              );
              sort = std.order.early (xs: xs |> std.List.sortBy (a: b: a |> self.lt b));
              isSorted = std.order.early (xs: xs |> std.List.isSortedBy (a: b: a |> self.lt b));
            }
          );

        laws =
          std.doc
            "Total order laws (`Eq` laws + antisymmetry, totality, transitivity, `eq`/`sort` consistency)."
            (
              Ord: xs:
              std.Eq.laws Ord xs
              // {
                conforms = Ord |> std.test.implements self;
                antisymmetry =
                  xs
                  |> std.test.forAllPairs "Ord.antisymmetry" (
                    a: b: (a |> Ord.compare b) == std.Ordering.invert (b |> Ord.compare a)
                  );
                totality = xs |> std.test.forAllPairs "Ord.totality" (a: b: (a |> Ord.lte b) || (b |> Ord.lte a));
                transitivity =
                  xs
                  |> std.test.forAllTriples "Ord.transitivity" (
                    a: b: c:
                    !((a |> Ord.lte b) && (b |> Ord.lte c)) || (a |> Ord.lte c)
                  );
                eqConsistency =
                  xs
                  |> std.test.forAllPairs "Ord.eqConsistency" (
                    a: b: (a |> Ord.eq b) == ((a |> Ord.compare b) == std.Ordering.Equal)
                  );
                sortIsSorted = Ord.sort xs |> Ord.isSorted |> std.test.ok;
              }
            );
      }
    );
}
