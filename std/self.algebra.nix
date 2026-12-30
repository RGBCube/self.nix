{ std, ... }:
{
  Combinable =
    std.document ''
      Associative binary combination trait (`a |> combine b`), deriving `concat1` and `times1`.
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

            cases.std.Combinable = {
              conforms = target |> std.test.implements std.Combinable;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Combinable.associativity" (
                  first: second: third:
                  ((first |> target.combine second) |> target.combine third)
                  |> std.cmp.eq (first |> target.combine (second |> target.combine third))
                );
            };
          }
        )
      )
      <| {
        combine = std.Value.abstract std.Function;

        concat1 =
          list:
          list
          |> std.List.head
          |> std.Option.map (
            head: list |> std.List.tail' |> std.List.fold head (acc: value: acc |> self.combine value)
          );

        times1 =
          count: value:
          (count |> std.Integer.lte 1)
          |> std.Bool.branch value (
            std.List.repeat (count |> std.Integer.sub 1) value
            |> std.List.fold value (acc: item: acc |> self.combine item)
          );
      }
    );

  Reducible =
    std.document ''
      Combinable with identity (`combinable-`): `empty` + associative `combine`, deriving `concat`, `when`, `times`, and `Dual`.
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
            combinable- = (std.metadataOf std.Combinable).std.test.spec;

            cases.std.Reducible = {
              conforms = target |> std.test.implements std.Reducible;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Reducible.leftIdentity" (
                  value: (target.empty |> target.combine value) |> std.cmp.eq value
                );
              rightIdentity =
                self.values
                |> std.test.forAll "std.Reducible.rightIdentity" (
                  value: (value |> target.combine target.empty) |> std.cmp.eq value
                );
              concatConsistency =
                (
                  target.concat self.values
                  |> std.cmp.eq (self.values |> std.List.fold target.empty (acc: value: acc |> target.combine value))
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        combinable- = std.Combinable;

        empty = std.Value.abstract std.Any;
        concat = list: list |> std.List.fold self.empty (acc: value: acc |> self.combine value);
        when = cond: value: cond |> std.Bool.branch value self.empty;
        times = count: value: std.List.repeat count value |> self.concat;

        Dual =
          std.document "Dual Reducible of `self` with flipped `combine` order."
          <| std.atom (
            std.Reducible
            |> std.fork {
              inherit (self) empty;
              combine = right: left: right |> self.combine left;
            }
          );
      }
    );

  Lattice =
    std.document ''
      Bounded lattice trait (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` Reducible views.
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

            cases.std.Lattice = {
              conforms = target |> std.test.implements std.Lattice;
              topBound =
                self.values
                |> std.test.forAll "std.Lattice.topBound" (
                  value:
                  (value |> target.lte target.top) |> std.Bool.and (value |> target.meet target.top |> target.eq value)
                );
              bottomBound =
                self.values
                |> std.test.forAll "std.Lattice.bottomBound" (
                  value:
                  (target.bottom |> target.lte value)
                  |> std.Bool.and (value |> target.join target.bottom |> target.eq value)
                );
              reflexivity =
                self.values |> std.test.forAll "std.Lattice.reflexivity" (value: value |> target.lte value);
              orderConsistency =
                self.values
                |> std.test.forAllPairs "std.Lattice.orderConsistency" (
                  left: right:
                  let
                    isLessOrEqual = left |> target.lte right;
                  in
                  (isLessOrEqual |> std.cmp.eq (left |> target.meet right |> target.eq left))
                  |> std.Bool.and (isLessOrEqual |> std.cmp.eq (left |> target.join right |> target.eq right))
                );
              meetCommutativity =
                self.values
                |> std.test.forAllPairs "std.Lattice.meetCommutativity" (
                  left: right: left |> target.meet right |> target.eq (right |> target.meet left)
                );
              meetIdempotence =
                self.values
                |> std.test.forAll "std.Lattice.meetIdempotence" (
                  value: value |> target.meet value |> target.eq value
                );
              meetAssociativity =
                self.values
                |> std.test.forAllTriples "std.Lattice.meetAssociativity" (
                  first: second: third:
                  (first |> target.meet second)
                  |> target.meet third
                  |> target.eq (first |> target.meet (second |> target.meet third))
                );
              joinCommutativity =
                self.values
                |> std.test.forAllPairs "std.Lattice.joinCommutativity" (
                  left: right: left |> target.join right |> target.eq (right |> target.join left)
                );
              joinIdempotence =
                self.values
                |> std.test.forAll "std.Lattice.joinIdempotence" (
                  value: value |> target.join value |> target.eq value
                );
              joinAssociativity =
                self.values
                |> std.test.forAllTriples "std.Lattice.joinAssociativity" (
                  first: second: third:
                  (first |> target.join second)
                  |> target.join third
                  |> target.eq (first |> target.join (second |> target.join third))
                );
              absorption =
                self.values
                |> std.test.forAllPairs "std.Lattice.absorption" (
                  left: right:
                  (left |> target.meet (left |> target.join right) |> target.eq left)
                  |> std.Bool.and (left |> target.join (left |> target.meet right) |> target.eq left)
                );
            };
          }
        )
      )
      <| {
        top = std.Value.abstract std.Any;
        bottom = std.Value.abstract std.Any;
        lte = std.Value.abstract std.Function;
        meet = std.Value.abstract std.Function;
        join = std.Value.abstract std.Function;

        gte = right: left: right |> self.lte left;
        eq = right: left: (left |> self.lte right) |> std.Bool.and (right |> self.lte left);
        meetAll = list: list |> std.List.fold self.top (acc: value: acc |> self.meet value);
        joinAll = list: list |> std.List.fold self.bottom (acc: value: acc |> self.join value);

        Meet =
          std.document "Meet Reducible of `self` (`empty = top`, `combine = meet`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.top;
              combine = self.meet;
            }
          );

        Join =
          std.document "Join Reducible of `self` (`empty = bottom`, `combine = join`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.bottom;
              combine = self.join;
            }
          );
      }
    );

  Numeric =
    std.document ''
      Ordered commutative ring trait (`orderable-`): `zero`, `one`, `add`, `mul`, `neg`, deriving `sub`, `abs`, `signum`, `sum`, `product`, and `Sum`/`Product` Reducibles.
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

            cases.std.Numeric = {
              conforms = target |> std.test.implements std.Numeric;
              sumReducible = {
                reducible- = (std.metadataOf std.Reducible).std.test.spec;
                target = target.Sum;
                inherit (self) values;
              };
              productReducible = {
                reducible- = (std.metadataOf std.Reducible).std.test.spec;
                target = target.Product;
                inherit (self) values;
              };
              addCommutativity =
                self.values
                |> std.test.forAllPairs "std.Numeric.addCommutativity" (
                  left: right: (left |> target.add right) |> std.cmp.eq (right |> target.add left)
                );
              mulCommutativity =
                self.values
                |> std.test.forAllPairs "std.Numeric.mulCommutativity" (
                  left: right: (left |> target.mul right) |> std.cmp.eq (right |> target.mul left)
                );
              addInverse =
                self.values
                |> std.test.forAll "std.Numeric.addInverse" (
                  value: (value |> target.add (target.neg value)) |> std.cmp.eq target.zero
                );
              subConsistency =
                self.values
                |> std.test.forAllPairs "std.Numeric.subConsistency" (
                  left: right: (left |> target.sub right) |> std.cmp.eq (left |> target.add (target.neg right))
                );
              distributive =
                self.values
                |> std.test.forAllTriples "std.Numeric.distributive" (
                  first: second: third:
                  (first |> target.mul (second |> target.add third))
                  |> std.cmp.eq ((first |> target.mul second) |> target.add (first |> target.mul third))
                );
              absSignum =
                self.values
                |> std.test.forAll "std.Numeric.absSignum" (
                  value: (target.abs value |> target.mul (target.signum value)) |> std.cmp.eq value
                );
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        zero = std.Value.abstract std.Any;
        one = std.Value.abstract std.Any;
        add = std.Value.abstract std.Function;
        mul = std.Value.abstract std.Function;
        neg = std.Value.abstract std.Function;

        sub = right: left: left |> self.add (self.neg right);
        abs = std.Function.applyIfBy (self.lt self.zero) self.neg;
        signum =
          value:
          (value |> self.lt self.zero)
          |> std.Bool.match {
            true = self.neg self.one;
            false =
              (value |> self.gt self.zero)
              |> std.Bool.match {
                true = self.one;
                false = self.zero;
              };
          };

        sum = list: list |> self.Sum.concat;
        product = list: list |> self.Product.concat;

        Sum =
          std.document "Additive Reducible of `self` (`empty = zero`, `combine = add`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.zero;
              combine = self.add;
            }
          );

        Product =
          std.document "Multiplicative Reducible of `self` (`empty = one`, `combine = mul`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.one;
              combine = self.mul;
            }
          );
      }
    );
}
