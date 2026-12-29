{ std, ... }:
{
  std.Int =
    std.doc ''
      Signed integer type (`Num`, `Ord`, `Sum`/`Product` Monoids) and integer operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        num- = std.test.specOf std.Num;
        target = self;
        values = [
          (-5)
          0
          1
          2
          7
        ];

        cases = {
          arith =
            (
              10
              |> self.add 5
              |> self.sub 3
              |> self.mul 2
            )
            |> std.test.eq 24;
          sumProduct =
            (
              (self.sum [ 1 2 3 4 ]) == 10
              && (self.product [ 2 3 4 ]) == 24
            )
            |> std.test.ok;
          divSafe = (7 |> self.div 2) |> std.test.eq (std.Option.Some 3);
          divZero = (7 |> self.div 0) |> std.test.eq std.Option.None;
          divZeroThrows = std.test.throws (7 |> self.div' 0);
          modSafe = (7 |> self.mod 3) |> std.test.eq (std.Option.Some 1);
          modZero = (7 |> self.mod 0) |> std.test.eq std.Option.None;
          negAbs = ((-5 |> self.abs) + (3 |> self.neg)) |> std.test.eq 2;
          clamp = (15 |> self.clamp 0 10) |> std.test.eq 10;
          parity = ((4 |> self.isEven) && (5 |> self.isOdd)) |> std.test.ok;
          parseOk = ("-42" |> self.parse) |> std.test.eq (std.Option.Some (-42));
          parseBad = ("042" |> self.parse) |> std.test.eq std.Option.None;
          parseThrows = std.test.throws ("abc" |> self.parse');
          toFloat = (42 |> self.toFloat) |> std.test.fits std.Float;
        };
      }
      <| {
        value- = std.Value.Atom "std.Int";
        num- = std.Num;

        compare = std.Ordering.fromCmp;
        zero = 0;
        one = 1;
        add = std.doc "Adds `y` to `x` (`x |> Int.add y`)." (y: x: x + y);
        mul = std.doc "Multiplies `x` by `y`." (y: x: x * y);
        neg = x: -x;

        div = std.doc "Safe integer division (`Option.None` on divide by zero)." (
          y: x: (y != 0) |> std.Bool.thenSome (builtins.div x y)
        );
        div' = y: x: x |> self.div y |> std.Option.expect' "Int.div': division by zero";
        mod = std.doc "Safe integer remainder (`Option.None` on divide by zero)." (
          y: x: (y != 0) |> std.Bool.thenSome (x - (builtins.div x y) * y)
        );
        mod' = y: x: x |> self.mod y |> std.Option.expect' "Int.mod': division by zero";
        isEven = x: (x |> self.mod' 2) == 0;
        isOdd = x: (x |> self.mod' 2) != 0;
        toString = builtins.toString;
        toFloat = std.doc "Converts an `Int` to a `Float` explicitly (`42 |> Int.toFloat == 42.0`)." (x: x + 0.0);
        parse = std.doc "Parses a base-10 integer string into `Option<Int>`." (
          s:
          (s |> std.Value.lte std.String)
          |> std.Bool.thenSome s
          |> std.Option.flatMap (std.String.match "-?(0|[1-9][0-9]*)")
          |> std.Option.map (std.Function.const (std.Json.decode' s))
        );
        parse' = s: s |> self.parse |> std.Option.expect' "Int.parse': invalid integer '${toString s}'";
      }
    );
}
