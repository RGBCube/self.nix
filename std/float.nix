{ std, ... }:
{
  std.Float =
    std.doc ''
      Floating-point number type (`Ord`, `Sum`/`Product` Monoids).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = {
          ord = std.Ord.laws self [
            (-1.5)
            0.0
            2.5
          ];
          sum = std.Monoid.laws self.Sum [
            0.0
            1.5
            2.5
          ];
          product = std.Monoid.laws self.Product [
            1.0
            2.0
            0.5
          ];
        };
        subtypesNumber = self |> std.test.subtypes std.Number;
        disjointFromInt = (self |> std.Type.disjoint std.Int) |> std.test.ok;
      }
      <| {
        type- = std.Type.Basic "float";
        ord- = std.Ord.Trait;

        compare = std.Ordering.fromCmp;
        add = y: x: x + y;
        sub = y: x: x - y;
        mul = y: x: x * y;
        div = y: x: (y != 0.0) |> std.Bool.thenSome (x / y);
        neg = x: -x;
        abs = x: if x < 0.0 then -x else x;

        Sum =
          std.doc "Additive float Monoid (`empty = 0.0`, `append = +`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
              empty = 0.0;
              append = y: x: x + y;
            }
          );

        Product =
          std.doc "Multiplicative float Monoid (`empty = 1.0`, `append = *`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
              empty = 1.0;
              append = y: x: x * y;
            }
          );
      }
    );
}
