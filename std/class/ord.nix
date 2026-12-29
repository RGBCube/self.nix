{ std, ... }:
{
  std.Ordering =
    std.doc ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Monoid` (`Equal` is identity).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = std.test.laws std.Monoid self {
          values = [
            self.Less
            self.Equal
            self.Greater
          ];
        };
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
        monoid- = std.Monoid;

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
      Total ordering trait (`eq-`), minimal definition `compare` (`a |> compare b -> Ordering`), deriving `eq`, `ne`, `lt`, `lte`, `gt`, `gte`, `min`, `max`, `clamp`, `sort`, `isSorted`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.interfaceOf std.Eq
        |> std.Value.meet (
          std.Value.OpenStruct {
            compare = std.Callable;
          }
        )
      )
      <| {
        eq- = std.Eq;

        compare =
          std.test.law "ord" (
            { values, ... }:
            {
              antisymmetry =
                values
                |> std.test.forAllPairs "Ord.antisymmetry" (
                  a: b: (a |> self.compare b) == (b |> self.compare a |> std.Ordering.invert)
                );
            }
          )
          <| std.Callable;

        eq =
          std.test.law "ord" (
            { values, ... }:
            {
              eqConsistency =
                values
                |> std.test.forAllPairs "Ord.eqConsistency" (
                  a: b: (a |> self.eq b) == ((a |> self.compare b) == std.Ordering.Equal)
                );
            }
          )
          <| (other: x: (x |> self.compare other) == std.Ordering.Equal);

        lt = other: x: (x |> self.compare other) == std.Ordering.Less;

        lte =
          std.test.law "ord" (
            { values, ... }:
            {
              totality = values |> std.test.forAllPairs "Ord.totality" (a: b: (a |> self.lte b) || (b |> self.lte a));
              transitivity = values |> std.test.transitive "Ord.transitivity" self.lte;
            }
          )
          <| (other: x: (x |> self.compare other) != std.Ordering.Greater);

        gt = other: x: (x |> self.compare other) == std.Ordering.Greater;
        gte = other: x: (x |> self.compare other) != std.Ordering.Less;
        min = other: x: if x |> self.lte other then x else other;
        max = other: x: if x |> self.gte other then x else other;
        clamp =
          lo: hi: x:
          x |> self.max lo |> self.min hi;

        sort =
          std.test.law "ord" (
            { values, ... }:
            {
              sortIsSorted = values |> self.sort |> self.isSorted |> std.test.ok;
            }
          )
          <| (xs: xs |> std.List.sortBy (a: b: a |> self.lt b));

        isSorted = xs: xs |> std.List.isSortedBy (a: b: a |> self.lt b);
      }
    );
}
