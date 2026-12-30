{ std }:
{
  Equatable =
    std.document ''
      Equivalence relation trait (`eq`, deriving `ne` and `by`).
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;

            cases.std.Equatable = {
              conforms = target |> std.test.implements std.Equatable;
              reflexivity =
                self.values |> std.test.forAll "std.Equatable.reflexivity" (value: value |> target.eq value);
              symmetry =
                self.values
                |> std.test.forAllPairs "std.Equatable.symmetry" (
                  left: right: (left |> target.eq right) |> std.cmp.eq (right |> target.eq left)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Equatable.transitivity" (
                  first: second: third:
                  ((first |> target.eq second) |> std.Bool.and (second |> target.eq third) |> std.Bool.not)
                  |> std.Bool.or (first |> target.eq third)
                );
              negation =
                self.values
                |> std.test.forAllPairs "std.Equatable.negation" (
                  left: right: (left |> target.ne right) |> std.cmp.eq (left |> target.eq right |> std.Bool.not)
                );
            };
          }
        )
      )
      <| {
        eq = std.Value.abstract std.Function;
        ne = other: value: value |> self.eq other |> std.Bool.not;
        by =
          key:
          std.evaluate {
            equatable- = std.Equatable;
            eq = other: value: key value |> self.eq (key other);
          };
      }
    );

  Ordering =
    std.document ''
      Three-way comparison result (`Less | Equal | Greater`), forming a lexicographic `Reducible`, `Bounded`, and `Steppable`.
    ''
    <| std.object (
      self:
      std.test.suite {
        reducible- = (std.metadataOf' std.Reducible).std.test.spec;
        bounded- = (std.metadataOf' std.Bounded).std.test.spec;
        steppable- = (std.metadataOf' std.Steppable).std.test.spec;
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
          (value |> std.cmp.lt other)
          |> std.Bool.match {
            true = self.Less;
            false =
              (value |> std.cmp.gt other)
              |> std.Bool.match {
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
      self:
      std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            equatable- = (std.metadataOf' std.Equatable).std.test.spec;

            cases.std.Orderable = {
              conforms = target |> std.test.implements std.Orderable;
              antisymmetry =
                self.values
                |> std.test.forAllPairs "std.Orderable.antisymmetry" (
                  left: right:
                  (left |> target.compare right) |> std.cmp.eq (right |> target.compare left |> std.Ordering.invert)
                );
              eqConsistency =
                self.values
                |> std.test.forAllPairs "std.Orderable.eqConsistency" (
                  left: right:
                  (left |> target.eq right)
                  |> std.cmp.eq ((left |> target.compare right) |> std.cmp.eq std.Ordering.Equal)
                );
              totality =
                self.values
                |> std.test.forAllPairs "std.Orderable.totality" (
                  left: right: (left |> target.lte right) |> std.Bool.or (right |> target.lte left)
                );
              transitivity =
                self.values
                |> std.test.forAllTriples "std.Orderable.transitivity" (
                  first: second: third:
                  ((first |> target.lte second) |> std.Bool.and (second |> target.lte third) |> std.Bool.not)
                  |> std.Bool.or (first |> target.lte third)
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
          other: value:
          value
          |> self.compare other
          |> std.Ordering.match {
            Less = std.Function.const false;
            Equal = std.Function.const true;
            Greater = std.Function.const false;
          };
        lt =
          other: value:
          value
          |> self.compare other
          |> std.Ordering.match {
            Less = std.Function.const true;
            Equal = std.Function.const false;
            Greater = std.Function.const false;
          };
        gt = other: value: other |> self.lt value;
        lte = other: value: value |> self.gt other |> std.Bool.not;
        gte = other: value: value |> self.lt other |> std.Bool.not;
        min = other: value: (value |> self.lte other) |> std.Bool.branch value other;
        max = other: value: (value |> self.gte other) |> std.Bool.branch value other;
        clamp =
          lo: hi: value:
          value |> self.max lo |> self.min hi;
        sort = list: list |> std.List.sortBy (left: right: left |> self.lt right);
        isSorted = list: list |> std.List.isSortedBy (left: right: left |> self.lt right);

        by =
          key:
          std.evaluate {
            orderable- = std.Orderable;
            compare = other: value: key value |> self.compare (key other);
          };

        thenBy =
          second:
          std.evaluate {
            orderable- = std.Orderable;
            compare =
              other: value: (value |> self.compare other) |> std.Ordering.combine (value |> second.compare other);
          };

        chain =
          orderings:
          std.evaluate {
            orderable- = std.Orderable;
            compare =
              other: value:
              orderings
              |> std.List.fold std.Ordering.Equal (
                acc: ordering: acc |> std.Ordering.combine (value |> ordering.compare other)
              );
          };
      }
    );

  Bounded =
    std.document ''
      Bounded totally-ordered trait (`orderable-`): `minBound` and `maxBound`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            orderable- = (std.metadataOf' std.Orderable).std.test.spec;

            cases.std.Bounded = {
              conforms = target |> std.test.implements std.Bounded;
              minIsLeast =
                self.values
                |> std.test.forAll "std.Bounded.minIsLeast" (value: target.minBound |> target.lte value);
              maxIsGreatest =
                self.values
                |> std.test.forAll "std.Bounded.maxIsGreatest" (value: value |> target.lte target.maxBound);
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
      Discrete steppable trait (`orderable-`): `next` and `prev` (`value -> Option value`), deriving `next'`, `prev'`, `range`, and `rangeUntil`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            orderable- = (std.metadataOf' std.Orderable).std.test.spec;

            cases.std.Steppable = {
              conforms = target |> std.test.implements std.Steppable;
              nextPrev =
                self.values
                |> std.test.forAll "std.Steppable.nextPrev" (
                  value:
                  value
                  |> target.next
                  |> std.Option.all (nextValue: (nextValue |> target.prev) |> std.cmp.eq (std.Option.Some value))
                );
              prevNext =
                self.values
                |> std.test.forAll "std.Steppable.prevNext" (
                  value:
                  value
                  |> target.prev
                  |> std.Option.all (prevValue: (prevValue |> target.next) |> std.cmp.eq (std.Option.Some value))
                );
              nextIncreases =
                self.values
                |> std.test.forAll "std.Steppable.nextIncreases" (
                  value: value |> target.next |> std.Option.all (nextValue: value |> target.lt nextValue)
                );
              prevDecreases =
                self.values
                |> std.test.forAll "std.Steppable.prevDecreases" (
                  value: value |> target.prev |> std.Option.all (prevValue: prevValue |> target.lt value)
                );
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        next = std.Value.abstract std.Function;
        prev = std.Value.abstract std.Function;

        next' = value: value |> self.next |> std.Option.expect' "std.Steppable.next': no next element";
        prev' = value: value |> self.prev |> std.Option.expect' "std.Steppable.prev': no previous element";

        range =
          hi: lo:
          std.List.unfold (
            curr:
            curr
            |> std.Option.filter (value: value |> self.lte hi)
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
            |> std.Option.filter (value: value |> self.lt hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);
      }
    );
}
