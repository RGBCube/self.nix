{ std }:
{
  Equatable =
    std.document ''
      Equivalence relation (`eq`, deriving `ne` and `by`).
    ''
    <| std.alias [
      "Eq"
      "PartialEq"
    ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Equatable = {
            implements = self.target |> std.test.implements std.Equatable;
            reflexivity =
              self.values |> std.test.forAll "std.Equatable.reflexivity" (value: value |> self.target.eq value);
            symmetry =
              self.values
              |> std.test.forAllPairs "std.Equatable.symmetry" (
                left: right: left |> self.target.eq right |> std.cmp.eq (right |> self.target.eq left)
              );
            transitivity =
              self.values
              |> std.test.forAllTriples "std.Equatable.transitivity" (
                first: second: third:
                first
                |> self.target.eq second
                |> std.Bool.and (second |> self.target.eq third)
                |> std.Bool.not
                |> std.Bool.or (first |> self.target.eq third)
              );
            negation =
              self.values
              |> std.test.forAllPairs "std.Equatable.negation" (
                left: right:
                left |> self.target.ne right |> std.cmp.eq (left |> self.target.eq right |> std.Bool.not)
              );
          };
        })
      )
      <| {
        eq = std.Contract.abstract std.Function;
        ne = other: value: value |> self.eq other |> std.Bool.not;
        by =
          std.alias [ "equating" ]
          <| (
            key:
            std.object {
              equatable- = std.Equatable;
              eq = other: value: key value |> self.eq (key other);
            }
          );
      }
    );

  Ordering =
    std.document ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Reducible`, `Bounded`, and `Steppable`.
    ''
    <| std.define (
      self:
      std.test {
        reducible- = std.test.of' std.Reducible;
        bounded- = std.test.of' std.Bounded;
        steppable- = std.test.of' std.Steppable;
        target = self;
        values = [
          self.Less
          self.Equal
          self.Greater
        ];

        cases = {
          invert = self.invert self.Less |> std.test.eq self.Greater;
          lexicographic =
            self.concat [
              self.Equal
              self.Less
              self.Greater
            ]
            |> std.test.eq self.Less;
          stepRange =
            self.rangeInclusive self.minBound self.maxBound
            |> std.test.eq [
              self.Less
              self.Equal
              self.Greater
            ];
        };
      }
      <| {
        contract- = std.Contract.Variant { inherit (self) Less Equal Greater; };
        reducible- = std.Reducible;
        bounded- = std.Bounded;
        steppable- = std.Steppable;

        Less = std.Contract.Unit "std.Ordering.Less";
        Equal = std.Contract.Unit "std.Ordering.Equal";
        Greater = std.Contract.Unit "std.Ordering.Greater";

        empty = self.Equal;
        combine =
          right: left:
          left
          |> self.match {
            Less = std.Function.const self.Less;
            Equal = std.Function.const right;
            Greater = std.Function.const self.Greater;
          };

        minBound = self.Less;
        maxBound = self.Greater;
        compare = other: value: self.toInteger value |> self.fromCompare (self.toInteger other);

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
          other: value:
          std.Bool.cond [
            {
              when = value |> std.cmp.lt other;
              value = self.Less;
            }
            {
              when = value |> std.cmp.gt other;
              value = self.Greater;
            }
          ] self.Equal;
      }
    );

  Orderable =
    std.document ''
      Total ordering (`equatable-`), minimal definition `compare` (`a |> compare b -> Ordering`), deriving `eq`, `ne`, `lt`, `lte`, `gt`, `gte`, `min`, `max`, `minAll`, `minAll'`, `maxAll`, `maxAll'`, `clamp`, `sort`, `isSorted`, `by`, `thenBy`, `chain`, and `Min`/`Max` Combinables.
    ''
    <| std.alias [ "Ord" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          equatable- = std.test.of' std.Equatable;

          cases.std.Orderable = {
            implements = self.target |> std.test.implements std.Orderable;
            antisymmetry =
              self.values
              |> std.test.forAllPairs "std.Orderable.antisymmetry" (
                left: right:
                left
                |> self.target.compare right
                |> std.cmp.eq (right |> self.target.compare left |> std.Ordering.invert)
              );
            eqConsistency =
              self.values
              |> std.test.forAllPairs "std.Orderable.eqConsistency" (
                left: right:
                left
                |> self.target.eq right
                |> std.cmp.eq (left |> self.target.compare right |> std.cmp.eq std.Ordering.Equal)
              );
            totality =
              self.values
              |> std.test.forAllPairs "std.Orderable.totality" (
                left: right: left |> self.target.lte right |> std.Bool.or (right |> self.target.lte left)
              );
            transitivity =
              self.values
              |> std.test.forAllTriples "std.Orderable.transitivity" (
                first: second: third:
                first
                |> self.target.lte second
                |> std.Bool.and (second |> self.target.lte third)
                |> std.Bool.not
                |> std.Bool.or (first |> self.target.lte third)
              );
            sortIsSorted =
              self.values
              |> self.target.sort
              |> self.target.isSorted
              |> std.test.ok;
            minMaxAllMatchSorted =
              let
                sorted = self.values |> self.target.sort;
              in
              (self.values |> self.target.minAll) == std.List.head sorted
              && (self.values |> self.target.maxAll) == std.List.last sorted
              |> std.test.ok;
          };
        })
      )
      <| {
        equatable- = std.Equatable;

        compare = std.Contract.abstract std.Function;
        eq = other: value: value |> self.compare other |> std.cmp.eq std.Ordering.Equal;
        lt = other: value: value |> self.compare other |> std.cmp.eq std.Ordering.Less;
        gt = other: value: other |> self.lt value;
        lte = other: value: value |> self.gt other |> std.Bool.not;
        gte = other: value: value |> self.lt other |> std.Bool.not;
        min = other: value: value |> self.lte other |> std.Bool.branch value other;
        max = other: value: value |> self.gte other |> std.Bool.branch value other;
        minAll = list: list |> std.List.minBy (left: right: left |> self.lt right);
        minAll' = list: list |> std.List.minBy' (left: right: left |> self.lt right);
        maxAll = list: list |> std.List.maxBy (left: right: left |> self.lt right);
        maxAll' = list: list |> std.List.maxBy' (left: right: left |> self.lt right);
        clamp =
          lo: hi: value:
          value |> self.max lo |> self.min hi;
        sort = list: list |> std.List.sortBy (left: right: left |> self.lt right);
        isSorted = list: list |> std.List.isSortedBy (left: right: left |> self.lt right);

        by =
          std.alias [ "comparing" ]
          <| (
            key:
            std.object {
              orderable- = std.Orderable;
              compare = other: value: key value |> self.compare (key other);
            }
          );

        thenBy =
          second:
          std.object {
            orderable- = std.Orderable;
            compare =
              other: value: value |> self.compare other |> std.Ordering.combine (value |> second.compare other);
          };

        chain =
          orderings:
          std.object {
            orderable- = std.Orderable;
            compare =
              other: value:
              orderings |> std.List.foldMap std.Ordering (ordering: value |> ordering.compare other);
          };

        Min =
          std.document "Minimum `Combinable` view of `self` (`combine = min`)."
          <| {
            combinable- = std.Combinable;
            combine = self.min;
          };

        Max =
          std.document "Maximum `Combinable` view of `self` (`combine = max`)."
          <| {
            combinable- = std.Combinable;
            combine = self.max;
          };
      }
    );

  Bounded =
    std.document ''
      Bounded total ordering (`orderable-`): `minBound` and `maxBound`, upgrading `Min`/`Max` to `Reducible` views.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          orderable- = std.test.of' std.Orderable;

          cases.std.Bounded = {
            implements = self.target |> std.test.implements std.Bounded;
            minIsLeast =
              self.values
              |> std.test.forAll "std.Bounded.minIsLeast" (value: self.target.minBound |> self.target.lte value);
            maxIsGreatest =
              self.values
              |> std.test.forAll "std.Bounded.maxIsGreatest" (
                value: value |> self.target.lte self.target.maxBound
              );
            boundsOrdered = self.target.minBound |> self.target.lte self.target.maxBound |> std.test.ok;
          };
        })
      )
      <| {
        orderable- = std.Orderable;

        minBound = std.Contract.abstract std.Any;
        maxBound = std.Contract.abstract std.Any;

        Min =
          std.document "Minimum `Reducible` view of `self` (`empty = maxBound`, `combine = min`)."
          <| {
            reducible- = std.Reducible;
            empty = self.maxBound;
            combine = self.min;
          };

        Max =
          std.document "Maximum `Reducible` view of `self` (`empty = minBound`, `combine = max`)."
          <| {
            reducible- = std.Reducible;
            empty = self.minBound;
            combine = self.max;
          };
      }
    );

  Steppable =
    std.document ''
      Discrete steppable ordering (`orderable-`): `next` and `prev` (`value -> Option value`), deriving `next'`, `prev'`, `rangeInclusive`, and `rangeExclusive`.
    ''
    <| std.alias [
      "Enum"
      "Step"
    ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          orderable- = std.test.of' std.Orderable;

          cases.std.Steppable = {
            implements = self.target |> std.test.implements std.Steppable;
            nextPrev =
              self.values
              |> std.test.forAll "std.Steppable.nextPrev" (
                value:
                value
                |> self.target.next
                |> std.Option.all (nextValue: nextValue |> self.target.prev |> std.cmp.eq (std.Option.Some value))
              );
            prevNext =
              self.values
              |> std.test.forAll "std.Steppable.prevNext" (
                value:
                value
                |> self.target.prev
                |> std.Option.all (prevValue: prevValue |> self.target.next |> std.cmp.eq (std.Option.Some value))
              );
            nextIncreases =
              self.values
              |> std.test.forAll "std.Steppable.nextIncreases" (
                value: value |> self.target.next |> std.Option.all (nextValue: value |> self.target.lt nextValue)
              );
            prevDecreases =
              self.values
              |> std.test.forAll "std.Steppable.prevDecreases" (
                value: value |> self.target.prev |> std.Option.all (prevValue: prevValue |> self.target.lt value)
              );
          };
        })
      )
      <| {
        orderable- = std.Orderable;

        next = std.Contract.abstract std.Function;
        prev = std.Contract.abstract std.Function;

        next' = value: value |> self.next |> std.Option.expect' "std.Steppable.next': no next element";
        prev' = value: value |> self.prev |> std.Option.expect' "std.Steppable.prev': no previous element";

        rangeInclusive =
          std.alias [
            "range"
            "rangeThrough"
          ]
          <| (
            lo: hi:
            std.List.unfold (
              curr:
              curr
              |> std.Option.filter (value: value |> self.lte hi)
              |> std.Option.map (value: {
                inherit value;
                next = value |> self.next;
              })
            ) (std.Option.Some lo)
          );

        rangeExclusive =
          std.alias [ "rangeUntil" ]
          <| (
            lo: hi:
            std.List.unfold (
              curr:
              curr
              |> std.Option.filter (value: value |> self.lt hi)
              |> std.Option.map (value: {
                inherit value;
                next = value |> self.next;
              })
            ) (std.Option.Some lo)
          );
      }
    );
}
