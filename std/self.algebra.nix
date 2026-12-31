{ std }:
{
  Combinable =
    std.document ''
      Associative binary combination (`a |> combine b`), deriving `concat` (on `std.List.NonEmpty`) and `times` (on `std.Integer.Positive`).
    ''
    <| std.alias [ "Semigroup" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Combinable = {
            implements = self.target |> std.test.implements std.Combinable;
            associativity =
              self.values
              |> std.test.forAllTriples "std.Combinable.associativity" (
                first: second: third:
                first
                |> self.target.combine second
                |> self.target.combine third
                |> std.cmp.eq (first |> self.target.combine (second |> self.target.combine third))
              );
          };
        })
      )
      <| {
        combine = std.Contract.abstract std.Function;

        concat = std.Function.Contract std.List.NonEmpty std.Any (
          std.List.NonEmpty.reduce' (acc: value: acc |> self.combine value)
        );

        times = std.Function.Contract std.Integer.Positive std.Function (
          count: value:
          std.List.repeat (count |> std.Integer.sub 1) value
          |> std.List.fold value (acc: item: acc |> self.combine item)
        );
      }
    );

  Reducible =
    std.document ''
      Combinable with identity (`combinable-`): `empty` + associative `combine`, deriving `concat`, `when`, `times`, and `Dual`.
    ''
    <| std.alias [ "Monoid" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          combinable- = std.test.of' std.Combinable;

          cases.std.Reducible = {
            implements = self.target |> std.test.implements std.Reducible;
            leftIdentity =
              self.values
              |> std.test.forAll "std.Reducible.leftIdentity" (
                value: self.target.empty |> self.target.combine value |> std.cmp.eq value
              );
            rightIdentity =
              self.values
              |> std.test.forAll "std.Reducible.rightIdentity" (
                value: value |> self.target.combine self.target.empty |> std.cmp.eq value
              );
            concatConsistency =
              self.target.concat self.values
              |> std.cmp.eq (
                self.values |> std.List.fold self.target.empty (acc: value: acc |> self.target.combine value)
              )
              |> std.test.ok;
          };
        })
      )
      <| {
        combinable- = std.Combinable;

        empty = std.Contract.abstract std.Any;
        concat = list: list |> std.List.fold self.empty (acc: value: acc |> self.combine value);
        when = cond: value: cond |> std.Bool.branch value self.empty;
        times = count: value: std.List.repeat count value |> self.concat;

        Dual =
          std.document "Dual Reducible of `self` with flipped `combine` order."
          <| std.atom (
            std.object {
              reducible- = std.Reducible;
              inherit (self) empty;
              combine = right: left: right |> self.combine left;
            }
          );
      }
    );

  Lattice =
    std.document ''
      Bounded lattice (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` Reducible views.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Lattice = {
            implements = self.target |> std.test.implements std.Lattice;
            topBound =
              self.values
              |> std.test.forAll "std.Lattice.topBound" (
                value:
                value
                |> self.target.lte self.target.top
                |> std.Bool.and (value |> self.target.meet self.target.top |> self.target.eq value)
              );
            bottomBound =
              self.values
              |> std.test.forAll "std.Lattice.bottomBound" (
                value:
                self.target.bottom
                |> self.target.lte value
                |> std.Bool.and (value |> self.target.join self.target.bottom |> self.target.eq value)
              );
            reflexivity =
              self.values |> std.test.forAll "std.Lattice.reflexivity" (value: value |> self.target.lte value);
            orderConsistency =
              self.values
              |> std.test.forAllPairs "std.Lattice.orderConsistency" (
                left: right:
                let
                  isLessOrEqual = left |> self.target.lte right;
                in
                isLessOrEqual
                |> std.cmp.eq (left |> self.target.meet right |> self.target.eq left)
                |> std.Bool.and (
                  isLessOrEqual |> std.cmp.eq (left |> self.target.join right |> self.target.eq right)
                )
              );
            meetCommutativity =
              self.values
              |> std.test.forAllPairs "std.Lattice.meetCommutativity" (
                left: right: left |> self.target.meet right |> self.target.eq (right |> self.target.meet left)
              );
            meetIdempotence =
              self.values
              |> std.test.forAll "std.Lattice.meetIdempotence" (
                value: value |> self.target.meet value |> self.target.eq value
              );
            meetAssociativity =
              self.values
              |> std.test.forAllTriples "std.Lattice.meetAssociativity" (
                first: second: third:
                first
                |> self.target.meet second
                |> self.target.meet third
                |> self.target.eq (first |> self.target.meet (second |> self.target.meet third))
              );
            joinCommutativity =
              self.values
              |> std.test.forAllPairs "std.Lattice.joinCommutativity" (
                left: right: left |> self.target.join right |> self.target.eq (right |> self.target.join left)
              );
            joinIdempotence =
              self.values
              |> std.test.forAll "std.Lattice.joinIdempotence" (
                value: value |> self.target.join value |> self.target.eq value
              );
            joinAssociativity =
              self.values
              |> std.test.forAllTriples "std.Lattice.joinAssociativity" (
                first: second: third:
                first
                |> self.target.join second
                |> self.target.join third
                |> self.target.eq (first |> self.target.join (second |> self.target.join third))
              );
            absorption =
              self.values
              |> std.test.forAllPairs "std.Lattice.absorption" (
                left: right:
                left
                |> self.target.meet (left |> self.target.join right)
                |> self.target.eq left
                |> std.Bool.and (left |> self.target.join (left |> self.target.meet right) |> self.target.eq left)
              );
          };
        })
      )
      <| {
        top = std.Contract.abstract std.Any;
        bottom = std.Contract.abstract std.Any;
        lte = std.Contract.abstract std.Function;
        meet = std.Contract.abstract std.Function;
        join = std.Contract.abstract std.Function;

        gte = right: left: right |> self.lte left;
        eq = right: left: left |> self.lte right |> std.Bool.and (right |> self.lte left);
        meetAll = list: list |> self.Meet.concat;
        joinAll = list: list |> self.Join.concat;

        Meet =
          std.document "Meet Reducible of `self` (`empty = top`, `combine = meet`)."
          <| {
            reducible- = std.Reducible;
            empty = self.top;
            combine = self.meet;
          };

        Join =
          std.document "Join Reducible of `self` (`empty = bottom`, `combine = join`)."
          <| {
            reducible- = std.Reducible;
            empty = self.bottom;
            combine = self.join;
          };
      }
    );

  Numeric =
    std.document ''
      Ordered commutative ring (`orderable-`): `zero`, `one`, `add`, `mul`, `neg`, deriving `sub`, `abs`, `signum`, `sum`, `product`, and `Sum`/`Product` Reducibles.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          orderable- = std.test.of' std.Orderable;

          cases.std.Numeric = {
            implements = self.target |> std.test.implements std.Numeric;
            sumReducible = {
              reducible- = std.test.of' std.Reducible;
              target = self.target.Sum;
              inherit (self) values;
            };
            productReducible = {
              reducible- = std.test.of' std.Reducible;
              target = self.target.Product;
              inherit (self) values;
            };
            addCommutativity =
              self.values
              |> std.test.forAllPairs "std.Numeric.addCommutativity" (
                left: right: left |> self.target.add right |> std.cmp.eq (right |> self.target.add left)
              );
            mulCommutativity =
              self.values
              |> std.test.forAllPairs "std.Numeric.mulCommutativity" (
                left: right: left |> self.target.mul right |> std.cmp.eq (right |> self.target.mul left)
              );
            addInverse =
              self.values
              |> std.test.forAll "std.Numeric.addInverse" (
                value: value |> self.target.add (self.target.neg value) |> std.cmp.eq self.target.zero
              );
            subConsistency =
              self.values
              |> std.test.forAllPairs "std.Numeric.subConsistency" (
                left: right:
                left |> self.target.sub right |> std.cmp.eq (left |> self.target.add (self.target.neg right))
              );
            distributive =
              self.values
              |> std.test.forAllTriples "std.Numeric.distributive" (
                first: second: third:
                first
                |> self.target.mul (second |> self.target.add third)
                |> std.cmp.eq (first |> self.target.mul second |> self.target.add (first |> self.target.mul third))
              );
            absSignum =
              self.values
              |> std.test.forAll "std.Numeric.absSignum" (
                value: self.target.abs value |> self.target.mul (self.target.signum value) |> std.cmp.eq value
              );
          };
        })
      )
      <| {
        orderable- = std.Orderable;

        zero = std.Contract.abstract std.Any;
        one = std.Contract.abstract std.Any;
        add = std.Contract.abstract std.Function;
        mul = std.Contract.abstract std.Function;
        neg = std.Contract.abstract std.Function;

        sub = right: left: left |> self.add (self.neg right);
        abs = std.Function.applyIfBy (self.lt self.zero) self.neg;
        signum =
          value:
          value
          |> self.compare self.zero
          |> std.Ordering.match {
            Less = std.Function.const (self.neg self.one);
            Equal = std.Function.const self.zero;
            Greater = std.Function.const self.one;
          };

        sum = list: list |> self.Sum.concat;
        product = list: list |> self.Product.concat;

        Sum =
          std.document "Additive Reducible of `self` (`empty = zero`, `combine = add`)."
          <| {
            reducible- = std.Reducible;
            empty = self.zero;
            combine = self.add;
          };

        Product =
          std.document "Multiplicative Reducible of `self` (`empty = one`, `combine = mul`)."
          <| {
            reducible- = std.Reducible;
            empty = self.one;
            combine = self.mul;
          };
      }
    );
}
