{ std, ... }:
{
  std.Combinable =
    std.doc ''
      Associative binary combination trait (`a |> combine b`), deriving `concat1` and `times1`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Combinable = {
              conforms = self.target |> std.test.implements std.Combinable;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Combinable.associativity" (
                  a: b: c:
                  ((a |> self.target.combine b) |> self.target.combine c)
                  |> std.cmp.eq (a |> self.target.combine (b |> self.target.combine c))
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
          |> std.Option.map (h: xs |> std.List.tail' |> std.List.fold h (acc: x: acc |> self.combine x));

        times1 =
          n: x:
          (n |> std.Int.lte 1)
          |> std.Bool.branch x (
            std.List.repeat (n |> std.Int.sub 1) x |> std.List.fold x (acc: v: acc |> self.combine v)
          );
      }
    );

  std.Reducible =
    std.doc ''
      Combinable with identity (`combinable-`): `empty` + associative `combine`, deriving `concat`, `when`, `times`, and `Dual`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            combinable- = std.test.specOf std.Combinable;

            cases.std.Reducible = {
              conforms = self.target |> std.test.implements std.Reducible;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Reducible.leftIdentity" (
                  x: (self.target.empty |> self.target.combine x) |> std.cmp.eq x
                );
              rightIdentity =
                self.values
                |> std.test.forAll "std.Reducible.rightIdentity" (
                  x: (x |> self.target.combine self.target.empty) |> std.cmp.eq x
                );
              concatConsistency =
                (
                  self.target.concat self.values
                  |> std.cmp.eq (self.values |> std.List.fold self.target.empty (acc: x: acc |> self.target.combine x))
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
        when = cond: x: cond |> std.Bool.branch x self.empty;
        times = n: x: std.List.repeat n x |> self.concat;

        Dual =
          std.doc "Dual Reducible of `self` with flipped `combine` order."
          <| std.atom (
            std.Reducible
            |> std.fork {
              inherit (self) empty;
              combine = b: a: b |> self.combine a;
            }
          );
      }
    );

  std.Lattice =
    std.doc ''
      Bounded lattice trait (`top`, `bottom`, `meet`, `join`, `lte`), deriving `gte`, `eq`, `meetAll`, `joinAll`, and `Meet`/`Join` Reducible views.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            L = self.target;
          in
          {
            spec- = std.test.Spec;

            cases.std.Lattice = {
              conforms = L |> std.test.implements std.Lattice;
              topBound =
                self.values
                |> std.test.forAll "std.Lattice.topBound" (
                  a: (a |> L.lte L.top) |> std.Bool.and (a |> L.meet L.top |> L.eq a)
                );
              bottomBound =
                self.values
                |> std.test.forAll "std.Lattice.bottomBound" (
                  a: (L.bottom |> L.lte a) |> std.Bool.and (a |> L.join L.bottom |> L.eq a)
                );
              reflexivity = self.values |> std.test.forAll "std.Lattice.reflexivity" (a: a |> L.lte a);
              orderConsistency =
                self.values
                |> std.test.forAllPairs "std.Lattice.orderConsistency" (
                  a: b:
                  let
                    le = a |> L.lte b;
                  in
                  (le |> std.cmp.eq (a |> L.meet b |> L.eq a))
                  |> std.Bool.and (le |> std.cmp.eq (a |> L.join b |> L.eq b))
                );
              meetComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.meetComm" (a: b: a |> L.meet b |> L.eq (b |> L.meet a));
              meetIdemp = self.values |> std.test.forAll "std.Lattice.meetIdemp" (a: a |> L.meet a |> L.eq a);
              meetAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.meetAssoc" (
                  a: b: c:
                  (a |> L.meet b) |> L.meet c |> L.eq (a |> L.meet (b |> L.meet c))
                );
              joinComm =
                self.values
                |> std.test.forAllPairs "std.Lattice.joinComm" (a: b: a |> L.join b |> L.eq (b |> L.join a));
              joinIdemp = self.values |> std.test.forAll "std.Lattice.joinIdemp" (a: a |> L.join a |> L.eq a);
              joinAssoc =
                self.values
                |> std.test.forAllTriples "std.Lattice.joinAssoc" (
                  a: b: c:
                  (a |> L.join b) |> L.join c |> L.eq (a |> L.join (b |> L.join c))
                );
              absorption =
                self.values
                |> std.test.forAllPairs "std.Lattice.absorption" (
                  a: b:
                  (a |> L.meet (a |> L.join b) |> L.eq a) |> std.Bool.and (a |> L.join (a |> L.meet b) |> L.eq a)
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
        eq = b: a: (a |> self.lte b) |> std.Bool.and (b |> self.lte a);
        meetAll = xs: xs |> std.List.fold self.top (acc: x: acc |> self.meet x);
        joinAll = xs: xs |> std.List.fold self.bottom (acc: x: acc |> self.join x);

        Meet =
          std.doc "Meet Reducible of `self` (`empty = top`, `combine = meet`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.top;
              combine = self.meet;
            }
          );

        Join =
          std.doc "Join Reducible of `self` (`empty = bottom`, `combine = join`)."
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

  std.Numeric =
    std.doc ''
      Ordered commutative ring trait (`orderable-`): `zero`, `one`, `add`, `mul`, `neg`, deriving `sub`, `abs`, `signum`, `sum`, `product`, and `Sum`/`Product` Reducibles.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            N = self.target;
          in
          {
            orderable- = std.test.specOf std.Orderable;

            cases.std.Numeric = {
              conforms = N |> std.test.implements std.Numeric;
              sumReducible = {
                reducible- = std.test.specOf std.Reducible;
                target = N.Sum;
                inherit (self) values;
              };
              productReducible = {
                reducible- = std.test.specOf std.Reducible;
                target = N.Product;
                inherit (self) values;
              };
              addComm =
                self.values
                |> std.test.forAllPairs "std.Numeric.addComm" (a: b: (a |> N.add b) |> std.cmp.eq (b |> N.add a));
              mulComm =
                self.values
                |> std.test.forAllPairs "std.Numeric.mulComm" (a: b: (a |> N.mul b) |> std.cmp.eq (b |> N.mul a));
              addInverse =
                self.values
                |> std.test.forAll "std.Numeric.addInverse" (a: (a |> N.add (N.neg a)) |> std.cmp.eq N.zero);
              subConsistency =
                self.values
                |> std.test.forAllPairs "std.Numeric.subConsistency" (
                  a: b: (a |> N.sub b) |> std.cmp.eq (a |> N.add (N.neg b))
                );
              distributive =
                self.values
                |> std.test.forAllTriples "std.Numeric.distributive" (
                  a: b: c:
                  (a |> N.mul (b |> N.add c)) |> std.cmp.eq ((a |> N.mul b) |> N.add (a |> N.mul c))
                );
              absSignum =
                self.values
                |> std.test.forAll "std.Numeric.absSignum" (a: (N.abs a |> N.mul (N.signum a)) |> std.cmp.eq a);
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
          |> std.Bool.match {
            true = self.neg self.one;
            false =
              (x |> self.gt self.zero)
              |> std.Bool.match {
                true = self.one;
                false = self.zero;
              };
          };

        sum = xs: xs |> self.Sum.concat;
        product = xs: xs |> self.Product.concat;

        Sum =
          std.doc "Additive Reducible of `self` (`empty = zero`, `combine = add`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.zero;
              combine = self.add;
            }
          );

        Product =
          std.doc "Multiplicative Reducible of `self` (`empty = one`, `combine = mul`)."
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
