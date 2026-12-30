{ std, ... }:
{
  std.Equatable =
    std.doc ''
      Equivalence relation trait (`eq`, deriving `ne` and `by`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Equatable = {
              conforms = self.target |> std.test.implements std.Equatable;
              reflexivity = self.values |> std.test.forAll "std.Equatable.reflexivity" (a: a |> self.target.eq a);
              symmetry =
                self.values
                |> std.test.forAllPairs "std.Equatable.symmetry" (
                  a: b: (a |> self.target.eq b) |> std.cmp.eq (b |> self.target.eq a)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Equatable.transitivity" (
                  a: b: c:
                  ((a |> self.target.eq b) |> std.Bool.and (b |> self.target.eq c) |> std.Bool.not)
                  |> std.Bool.or (a |> self.target.eq c)
                );
              negation =
                self.values
                |> std.test.forAllPairs "std.Equatable.negation" (
                  a: b: (a |> self.target.ne b) |> std.cmp.eq (a |> self.target.eq b |> std.Bool.not)
                );
            };
          }
        )
      )
      <| {
        eq = std.Value.abstract std.Function;
        ne = other: x: x |> self.eq other |> std.Bool.not;
        by =
          key:
          std.Equatable
          |> std.fork {
            eq = other: x: key x |> self.eq (key other);
          };
      }
    );

  std.Ordering =
    std.doc ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Reducible`, `Bounded`, and `Steppable`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        reducible- = std.test.specOf std.Reducible;
        bounded- = std.test.specOf std.Bounded;
        steppable- = std.test.specOf std.Steppable;
        target = self;
        values = [
          self.Less
          self.Equal
          self.Greater
        ];

        cases = {
          invert = self.invert self.Less |> std.test.eq self.Greater;
          lexicographic =
            (self.concat [
              self.Equal
              self.Less
              self.Greater
            ])
            |> std.test.eq self.Less;
          stepRange =
            (self.minBound |> self.range self.maxBound)
            |> std.test.eq [
              self.Less
              self.Equal
              self.Greater
            ];
        };
      }
      <| {
        variant- = std.Value.Variant { inherit (self) Less Equal Greater; };
        reducible- = std.Reducible;
        bounded- = std.Bounded;
        steppable- = std.Steppable;

        Less = std.Value.Unit "std.Ordering.Less";
        Equal = std.Value.Unit "std.Ordering.Equal";
        Greater = std.Value.Unit "std.Ordering.Greater";

        empty = self.Equal;
        combine =
          b: a:
          a
          |> self.match {
            Less = std.Function.const self.Less;
            Equal = std.Function.const b;
            Greater = std.Function.const self.Greater;
          };

        minBound = self.Less;
        maxBound = self.Greater;
        compare = other: x: self.toInt x |> self.fromCmp (self.toInt other);

        next = self.match {
          Less = std.Function.const (std.Option.Some self.Equal);
          Equal = std.Function.const (std.Option.Some self.Greater);
          Greater = std.Function.const std.Option.None;
        };

        prev = self.match {
          Less = std.Function.const std.Option.None;
          Equal = std.Function.const (std.Option.Some self.Less);
          Greater = std.Function.const (std.Option.Some self.Equal);
        };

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
          (x |> std.cmp.lt other)
          |> std.Bool.match {
            true = self.Less;
            false =
              (x |> std.cmp.gt other)
              |> std.Bool.match {
                true = self.Greater;
                false = self.Equal;
              };
          };
      }
    );

  std.Orderable =
    std.doc ''
      Total ordering trait (`equatable-`), minimal definition `compare` (`a |> compare b -> Ordering`), deriving `eq`, `ne`, `lt`, `lte`, `gt`, `gte`, `min`, `max`, `clamp`, `sort`, `isSorted`, `by`, `thenBy`, and `chain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            equatable- = std.test.specOf std.Equatable;

            cases.std.Orderable = {
              conforms = self.target |> std.test.implements std.Orderable;
              antisymmetry =
                self.values
                |> std.test.forAllPairs "std.Orderable.antisymmetry" (
                  a: b: (a |> self.target.compare b) |> std.cmp.eq (b |> self.target.compare a |> std.Ordering.invert)
                );
              eqConsistency =
                self.values
                |> std.test.forAllPairs "std.Orderable.eqConsistency" (
                  a: b:
                  (a |> self.target.eq b)
                  |> std.cmp.eq ((a |> self.target.compare b) |> std.cmp.eq std.Ordering.Equal)
                );
              totality =
                self.values
                |> std.test.forAllPairs "std.Orderable.totality" (
                  a: b: (a |> self.target.lte b) |> std.Bool.or (b |> self.target.lte a)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Orderable.transitivity" (
                  a: b: c:
                  ((a |> self.target.lte b) |> std.Bool.and (b |> self.target.lte c) |> std.Bool.not)
                  |> std.Bool.or (a |> self.target.lte c)
                );
              sortIsSorted =
                self.values
                |> self.target.sort
                |> self.target.isSorted
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        equatable- = std.Equatable;

        compare = std.Value.abstract std.Function;
        eq =
          other: x:
          x
          |> self.compare other
          |> std.Ordering.match {
            Less = std.Function.const false;
            Equal = std.Function.const true;
            Greater = std.Function.const false;
          };
        lt =
          other: x:
          x
          |> self.compare other
          |> std.Ordering.match {
            Less = std.Function.const true;
            Equal = std.Function.const false;
            Greater = std.Function.const false;
          };
        gt = other: x: other |> self.lt x;
        lte = other: x: x |> self.gt other |> std.Bool.not;
        gte = other: x: x |> self.lt other |> std.Bool.not;
        min = other: x: (x |> self.lte other) |> std.Bool.branch x other;
        max = other: x: (x |> self.gte other) |> std.Bool.branch x other;
        clamp =
          lo: hi: x:
          x |> self.max lo |> self.min hi;
        sort = xs: xs |> std.List.sortBy (a: b: a |> self.lt b);
        isSorted = xs: xs |> std.List.isSortedBy (a: b: a |> self.lt b);

        by =
          key:
          std.Orderable
          |> std.fork {
            compare = other: x: key x |> self.compare (key other);
          };

        thenBy =
          second:
          std.Orderable
          |> std.fork {
            compare = other: x: (x |> self.compare other) |> std.Ordering.combine (x |> second.compare other);
          };

        chain =
          ords:
          std.Orderable
          |> std.fork {
            compare =
              other: x:
              ords |> std.List.fold std.Ordering.Equal (acc: ord: acc |> std.Ordering.combine (x |> ord.compare other));
          };
      }
    );

  std.Bounded =
    std.doc ''
      Bounded totally-ordered trait (`orderable-`): `minBound` and `maxBound`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            B = self.target;
          in
          {
            orderable- = std.test.specOf std.Orderable;

            cases.std.Bounded = {
              conforms = B |> std.test.implements std.Bounded;
              minIsLeast = self.values |> std.test.forAll "std.Bounded.minIsLeast" (a: B.minBound |> B.lte a);
              maxIsGreatest =
                self.values |> std.test.forAll "std.Bounded.maxIsGreatest" (a: a |> B.lte B.maxBound);
              boundsOrdered = (B.minBound |> B.lte B.maxBound) |> std.test.ok;
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        minBound = std.Value.abstract std.Any;
        maxBound = std.Value.abstract std.Any;
      }
    );

  std.Steppable =
    std.doc ''
      Discrete steppable trait (`orderable-`): `next` and `prev` (`a -> Option a`), deriving `next'`, `prev'`, `range`, and `rangeUntil`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            S = self.target;
          in
          {
            orderable- = std.test.specOf std.Orderable;

            cases.std.Steppable = {
              conforms = S |> std.test.implements std.Steppable;
              nextPrev =
                self.values
                |> std.test.forAll "std.Steppable.nextPrev" (
                  x: x |> S.next |> std.Option.all (n: (n |> S.prev) |> std.cmp.eq (std.Option.Some x))
                );
              prevNext =
                self.values
                |> std.test.forAll "std.Steppable.prevNext" (
                  x: x |> S.prev |> std.Option.all (p: (p |> S.next) |> std.cmp.eq (std.Option.Some x))
                );
              nextIncreases =
                self.values
                |> std.test.forAll "std.Steppable.nextIncreases" (
                  x: x |> S.next |> std.Option.all (n: x |> S.lt n)
                );
              prevDecreases =
                self.values
                |> std.test.forAll "std.Steppable.prevDecreases" (
                  x: x |> S.prev |> std.Option.all (p: p |> S.lt x)
                );
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        next = std.Value.abstract std.Function;
        prev = std.Value.abstract std.Function;

        next' = x: x |> self.next |> std.Option.expect' "Steppable.next': no next element";
        prev' = x: x |> self.prev |> std.Option.expect' "Steppable.prev': no previous element";

        range =
          hi: lo:
          std.List.unfold (
            cur:
            cur
            |> std.Option.filter (x: x |> self.lte hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);

        rangeUntil =
          hi: lo:
          std.List.unfold (
            cur:
            cur
            |> std.Option.filter (x: x |> self.lt hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);
      }
    );
}
