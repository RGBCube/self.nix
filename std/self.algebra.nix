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
                  a: b: c:
                  ((a |> target.combine b) |> target.combine c)
                  |> std.cmp.eq (a |> target.combine (b |> target.combine c))
                );
            };
          }
        )
      )
      <| {
        combine = std.Value.abstract std.Function;

        concat1 =
          xs:
          xs
          |> std.List.head
          |> std.Option.map (
            head: xs |> std.List.tail' |> std.List.fold head (acc: x: acc |> self.combine x)
          );

        times1 =
          count: x:
          (count |> std.Integer.lte 1)
          |> std.Boolean.branch x (
            std.List.repeat (count |> std.Integer.sub 1) x
            |> std.List.fold x (acc: value: acc |> self.combine value)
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
                  x: (target.empty |> target.combine x) |> std.cmp.eq x
                );
              rightIdentity =
                self.values
                |> std.test.forAll "std.Reducible.rightIdentity" (
                  x: (x |> target.combine target.empty) |> std.cmp.eq x
                );
              concatConsistency =
                (
                  target.concat self.values
                  |> std.cmp.eq (self.values |> std.List.fold target.empty (acc: x: acc |> target.combine x))
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        combinable- = std.Combinable;

        empty = std.Value.abstract std.Any;
        concat = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.combine x);
        when = cond: x: cond |> std.Boolean.branch x self.empty;
        times = count: x: std.List.repeat count x |> self.concat;

        Dual =
          std.document "Dual Reducible of `self` with flipped `combine` order."
          <| std.atom (
            std.Reducible
            |> std.fork {
              inherit (self) empty;
              combine = b: a: b |> self.combine a;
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
                  a: (a |> target.lte target.top) |> std.Boolean.and (a |> target.meet target.top |> target.eq a)
                );
              bottomBound =
                self.values
                |> std.test.forAll "std.Lattice.bottomBound" (
                  a:
                  (target.bottom |> target.lte a) |> std.Boolean.and (a |> target.join target.bottom |> target.eq a)
                );
              reflexivity = self.values |> std.test.forAll "std.Lattice.reflexivity" (a: a |> target.lte a);
              orderConsistency =
                self.values
                |> std.test.forAllPairs "std.Lattice.orderConsistency" (
                  a: b:
                  let
                    isLessOrEqual = a |> target.lte b;
                  in
                  (isLessOrEqual |> std.cmp.eq (a |> target.meet b |> target.eq a))
                  |> std.Boolean.and (isLessOrEqual |> std.cmp.eq (a |> target.join b |> target.eq b))
                );
              meetComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.meetComm" (
                  a: b: a |> target.meet b |> target.eq (b |> target.meet a)
                );
              meetIdemp =
                self.values |> std.test.forAll "std.Lattice.meetIdemp" (a: a |> target.meet a |> target.eq a);
              meetAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.meetAssoc" (
                  a: b: c:
                  (a |> target.meet b) |> target.meet c |> target.eq (a |> target.meet (b |> target.meet c))
                );
              joinComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.joinComm" (
                  a: b: a |> target.join b |> target.eq (b |> target.join a)
                );
              joinIdemp =
                self.values |> std.test.forAll "std.Lattice.joinIdemp" (a: a |> target.join a |> target.eq a);
              joinAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.joinAssoc" (
                  a: b: c:
                  (a |> target.join b) |> target.join c |> target.eq (a |> target.join (b |> target.join c))
                );
              absorption =
                self.values
                |> std.test.forAllPairs "std.Lattice.absorption" (
                  a: b:
                  (a |> target.meet (a |> target.join b) |> target.eq a)
                  |> std.Boolean.and (a |> target.join (a |> target.meet b) |> target.eq a)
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

        gte = b: a: b |> self.lte a;
        eq = b: a: (a |> self.lte b) |> std.Boolean.and (b |> self.lte a);
        meetAll = xs: xs |> std.List.fold self.top (acc: x: acc |> self.meet x);
        joinAll = xs: xs |> std.List.fold self.bottom (acc: x: acc |> self.join x);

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
              addComm =
                self.values
                |> std.test.forAllPairs "std.Numeric.addComm" (
                  a: b: (a |> target.add b) |> std.cmp.eq (b |> target.add a)
                );
              mulComm =
                self.values
                |> std.test.forAllPairs "std.Numeric.mulComm" (
                  a: b: (a |> target.mul b) |> std.cmp.eq (b |> target.mul a)
                );
              addInverse =
                self.values
                |> std.test.forAll "std.Numeric.addInverse" (
                  a: (a |> target.add (target.neg a)) |> std.cmp.eq target.zero
                );
              subConsistency =
                self.values
                |> std.test.forAllPairs "std.Numeric.subConsistency" (
                  a: b: (a |> target.sub b) |> std.cmp.eq (a |> target.add (target.neg b))
                );
              distributive =
                self.values
                |> std.test.forAllTriples "std.Numeric.distributive" (
                  a: b: c:
                  (a |> target.mul (b |> target.add c))
                  |> std.cmp.eq ((a |> target.mul b) |> target.add (a |> target.mul c))
                );
              absSignum =
                self.values
                |> std.test.forAll "std.Numeric.absSignum" (
                  a: (target.abs a |> target.mul (target.signum a)) |> std.cmp.eq a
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

        sub = y: x: x |> self.add (self.neg y);
        abs = std.Function.applyIfBy (self.lt self.zero) self.neg;
        signum =
          x:
          (x |> self.lt self.zero)
          |> std.Boolean.match {
            true = self.neg self.one;
            false =
              (x |> self.gt self.zero)
              |> std.Boolean.match {
                true = self.one;
                false = self.zero;
              };
          };

        sum = xs: xs |> self.Sum.concat;
        product = xs: xs |> self.Product.concat;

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
