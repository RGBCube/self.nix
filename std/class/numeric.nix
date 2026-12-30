{ std, ... }:
{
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
        add = std.Value.abstract std.Callable;
        mul = std.Value.abstract std.Callable;
        neg = std.Value.abstract std.Callable;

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
          std.doc "Additive Reducible of `self` (`empty = zero`, `append = add`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.zero;
              append = self.add;
            }
          );

        Product =
          std.doc "Multiplicative Reducible of `self` (`empty = one`, `append = mul`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.one;
              append = self.mul;
            }
          );
      }
    );
}
