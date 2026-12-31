{ std }:
{
  Combinable =
    std.document ''
      Associative binary combination trait (`a |> combine b`), deriving `concat1` and `times1`.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          spec- = std.test.Spec;

          cases.std.Combinable = {
            conforms = self.target |> std.test.implements std.Combinable;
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
          count
          |> std.Integer.lte 1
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
      self:
      std.test.spec (
        std.object (self: {
          combinable- = (std.metadataOf' std.Combinable).std.test.spec;

          cases.std.Reducible = {
            conforms = self.target |> std.test.implements std.Reducible;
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

        empty = std.Value.abstract std.Any;
        concat = list: list |> std.List.fold self.empty (acc: value: acc |> self.combine value);
        when = cond: value: cond |> std.Bool.branch value self.empty;
        times = count: value: std.List.repeat count value |> self.concat;

        Dual =
          std.document "Dual Reducible of `self` with flipped `combine` order."
          <| std.atom (
            std.evaluate {
              reducible- = std.Reducible;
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
      self:
      std.test.spec (
        std.object (self: {
          spec- = std.test.Spec;

          cases.std.Lattice = {
            conforms = self.target |> std.test.implements std.Lattice;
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
        top = std.Value.abstract std.Any;
        bottom = std.Value.abstract std.Any;
        lte = std.Value.abstract std.Function;
        meet = std.Value.abstract std.Function;
        join = std.Value.abstract std.Function;

        gte = right: left: right |> self.lte left;
        eq = right: left: left |> self.lte right |> std.Bool.and (right |> self.lte left);
        meetAll = list: list |> std.List.fold self.top (acc: value: acc |> self.meet value);
        joinAll = list: list |> std.List.fold self.bottom (acc: value: acc |> self.join value);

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
      Ordered commutative ring trait (`orderable-`): `zero`, `one`, `add`, `mul`, `neg`, deriving `sub`, `abs`, `signum`, `sum`, `product`, and `Sum`/`Product` Reducibles.
    ''
    <| std.object (
      self:
      std.test.spec (
        std.object (self: {
          orderable- = (std.metadataOf' std.Orderable).std.test.spec;

          cases.std.Numeric = {
            conforms = self.target |> std.test.implements std.Numeric;
            sumReducible = {
              reducible- = (std.metadataOf' std.Reducible).std.test.spec;
              target = self.target.Sum;
              inherit (self) values;
            };
            productReducible = {
              reducible- = (std.metadataOf' std.Reducible).std.test.spec;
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

        zero = std.Value.abstract std.Any;
        one = std.Value.abstract std.Any;
        add = std.Value.abstract std.Function;
        mul = std.Value.abstract std.Function;
        neg = std.Value.abstract std.Function;

        sub = right: left: left |> self.add (self.neg right);
        abs = std.Function.applyIfBy (self.lt self.zero) self.neg;
        signum =
          value:
          value
          |> self.lt self.zero
          |> std.Bool.match {
            true = self.neg self.one;
            false =
              value
              |> self.gt self.zero
              |> std.Bool.match {
                true = self.one;
                false = self.zero;
              };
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
