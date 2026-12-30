{ std, ... }:
{
  Equatable =
    std.document ''
      Equivalence relation trait (`eq`, deriving `ne` and `by`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;

            cases.std.Equatable = {
              conforms = target |> std.test.implements std.Equatable;
              reflexivity = self.values |> std.test.forAll "std.Equatable.reflexivity" (a: a |> target.eq a);
              symmetry =
                self.values
                |> std.test.forAllPairs "std.Equatable.symmetry" (
                  a: b: (a |> target.eq b) |> std.cmp.eq (b |> target.eq a)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Equatable.transitivity" (
                  a: b: c:
                  ((a |> target.eq b) |> std.Boolean.and (b |> target.eq c) |> std.Boolean.not)
                  |> std.Boolean.or (a |> target.eq c)
                );
              negation =
                self.values
                |> std.test.forAllPairs "std.Equatable.negation" (
                  a: b: (a |> target.ne b) |> std.cmp.eq (a |> target.eq b |> std.Boolean.not)
                );
            };
          }
        )
      )
      <| {
        eq = std.Value.abstract std.Function;
        ne = other: x: x |> self.eq other |> std.Boolean.not;
        by =
          key:
          std.Equatable
          |> std.fork {
            eq = other: x: key x |> self.eq (key other);
          };
      }
    );

  Ordering =
    std.document ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Reducible`, `Bounded`, and `Steppable`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        reducible- = (std.metadataOf std.Reducible).std.test.spec;
        bounded- = (std.metadataOf std.Bounded).std.test.spec;
        steppable- = (std.metadataOf std.Steppable).std.test.spec;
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
        compare = other: x: self.toInteger x |> self.fromCompare (self.toInteger other);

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

        toInteger = self.match {
          Less = std.Function.const (-1);
          Equal = std.Function.const 0;
          Greater = std.Function.const 1;
        };

        fromCompare =
          other: x:
          (x |> std.cmp.lt other)
          |> std.Boolean.match {
            true = self.Less;
            false =
              (x |> std.cmp.gt other)
              |> std.Boolean.match {
                true = self.Greater;
                false = self.Equal;
              };
          };
      }
    );

  Orderable =
    std.document ''
      Total ordering trait (`equatable-`), minimal definition `compare` (`a |> compare b -> Ordering`), deriving `eq`, `ne`, `lt`, `lte`, `gt`, `gte`, `min`, `max`, `clamp`, `sort`, `isSorted`, `by`, `thenBy`, and `chain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            equatable- = (std.metadataOf std.Equatable).std.test.spec;

            cases.std.Orderable = {
              conforms = target |> std.test.implements std.Orderable;
              antisymmetry =
                self.values
                |> std.test.forAllPairs "std.Orderable.antisymmetry" (
                  a: b: (a |> target.compare b) |> std.cmp.eq (b |> target.compare a |> std.Ordering.invert)
                );
              eqConsistency =
                self.values
                |> std.test.forAllPairs "std.Orderable.eqConsistency" (
                  a: b: (a |> target.eq b) |> std.cmp.eq ((a |> target.compare b) |> std.cmp.eq std.Ordering.Equal)
                );
              totality =
                self.values
                |> std.test.forAllPairs "std.Orderable.totality" (
                  a: b: (a |> target.lte b) |> std.Boolean.or (b |> target.lte a)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Orderable.transitivity" (
                  a: b: c:
                  ((a |> target.lte b) |> std.Boolean.and (b |> target.lte c) |> std.Boolean.not)
                  |> std.Boolean.or (a |> target.lte c)
                );
              sortIsSorted =
                self.values
                |> target.sort
                |> target.isSorted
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
        lte = other: x: x |> self.gt other |> std.Boolean.not;
        gte = other: x: x |> self.lt other |> std.Boolean.not;
        min = other: x: (x |> self.lte other) |> std.Boolean.branch x other;
        max = other: x: (x |> self.gte other) |> std.Boolean.branch x other;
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
          orderings:
          std.Orderable
          |> std.fork {
            compare =
              other: x:
              orderings
              |> std.List.fold std.Ordering.Equal (
                acc: ordering: acc |> std.Ordering.combine (x |> ordering.compare other)
              );
          };
      }
    );

  Bounded =
    std.document ''
      Bounded totally-ordered trait (`orderable-`): `minBound` and `maxBound`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            orderable- = (std.metadataOf std.Orderable).std.test.spec;

            cases.std.Bounded = {
              conforms = target |> std.test.implements std.Bounded;
              minIsLeast =
                self.values |> std.test.forAll "std.Bounded.minIsLeast" (a: target.minBound |> target.lte a);
              maxIsGreatest =
                self.values |> std.test.forAll "std.Bounded.maxIsGreatest" (a: a |> target.lte target.maxBound);
              boundsOrdered = (target.minBound |> target.lte target.maxBound) |> std.test.ok;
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

  Steppable =
    std.document ''
      Discrete steppable trait (`orderable-`): `next` and `prev` (`a -> Option a`), deriving `next'`, `prev'`, `range`, and `rangeUntil`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            orderable- = (std.metadataOf std.Orderable).std.test.spec;

            cases.std.Steppable = {
              conforms = target |> std.test.implements std.Steppable;
              nextPrev =
                self.values
                |> std.test.forAll "std.Steppable.nextPrev" (
                  x:
                  x
                  |> target.next
                  |> std.Option.all (nextValue: (nextValue |> target.prev) |> std.cmp.eq (std.Option.Some x))
                );
              prevNext =
                self.values
                |> std.test.forAll "std.Steppable.prevNext" (
                  x:
                  x
                  |> target.prev
                  |> std.Option.all (prevValue: (prevValue |> target.next) |> std.cmp.eq (std.Option.Some x))
                );
              nextIncreases =
                self.values
                |> std.test.forAll "std.Steppable.nextIncreases" (
                  x: x |> target.next |> std.Option.all (nextValue: x |> target.lt nextValue)
                );
              prevDecreases =
                self.values
                |> std.test.forAll "std.Steppable.prevDecreases" (
                  x: x |> target.prev |> std.Option.all (prevValue: prevValue |> target.lt x)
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
            curr:
            curr
            |> std.Option.filter (x: x |> self.lte hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);

        rangeUntil =
          hi: lo:
          std.List.unfold (
            curr:
            curr
            |> std.Option.filter (x: x |> self.lt hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);
      }
    );
}
