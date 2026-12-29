{ std, ... }:
{
  std.Num =
    std.doc ''
      Ordered commutative ring trait (`ord-`): `zero`, `one`, `add`, `mul`, `neg`, deriving `sub`, `abs`, `signum`, `sum`, `product`, and `Sum`/`Product` Monoids.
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
            ord- = std.test.specOf std.Ord;

            cases.std.Num = {
              conforms = N |> std.test.implements std.Num;
              sumMonoid = {
                monoid- = std.test.specOf std.Monoid;
                target = N.Sum;
                inherit (self) values;
              };
              productMonoid = {
                monoid- = std.test.specOf std.Monoid;
                target = N.Product;
                inherit (self) values;
              };
              addComm =
                self.values
                |> std.test.forAllPairs "std.Num.addComm" (a: b: (a |> N.add b) == (b |> N.add a));
              mulComm =
                self.values
                |> std.test.forAllPairs "std.Num.mulComm" (a: b: (a |> N.mul b) == (b |> N.mul a));
              addInverse =
                self.values
                |> std.test.forAll "std.Num.addInverse" (a: (a |> N.add (N.neg a)) == N.zero);
              subConsistency =
                self.values
                |> std.test.forAllPairs "std.Num.subConsistency" (
                  a: b: (a |> N.sub b) == (a |> N.add (N.neg b))
                );
              distributive =
                self.values
                |> std.test.forAllTriples "std.Num.distributive" (
                  a: b: c:
                  (a |> N.mul (b |> N.add c)) == ((a |> N.mul b) |> N.add (a |> N.mul c))
                );
              absSignum =
                self.values
                |> std.test.forAll "std.Num.absSignum" (a: (N.abs a |> N.mul (N.signum a)) == a);
            };
          }
        )
      )
      <| {
        ord- = std.Ord;

        zero = std.Value.abstract std.Any;
        one = std.Value.abstract std.Any;
        add = std.Value.abstract std.Callable;
        mul = std.Value.abstract std.Callable;
        neg = std.Value.abstract std.Callable;

        sub = y: x: x |> self.add (self.neg y);
        abs = x: if x |> self.lt self.zero then self.neg x else x;
        signum =
          x:
          if x |> self.lt self.zero then
            self.neg self.one
          else if x |> self.gt self.zero then
            self.one
          else
            self.zero;

        sum = xs: xs |> self.Sum.concat;
        product = xs: xs |> self.Product.concat;

        Sum =
          std.doc "Additive Monoid of `self` (`empty = zero`, `append = add`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.zero;
              append = self.add;
            }
          );

        Product =
          std.doc "Multiplicative Monoid of `self` (`empty = one`, `append = mul`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.one;
              append = self.mul;
            }
          );
      }
    );
}
