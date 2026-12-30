{ std, ... }:
{
  std.Int =
    std.doc ''
      Signed integer type (`Numeric`, `Steppable`, `Orderable`, `Sum`/`Product` Reducibles) and integer operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        numeric- = std.test.specOf std.Numeric;
        steppable- = std.test.specOf std.Steppable;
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
              (self.sum [
                1
                2
                3
                4
              ]) == 10
              &&
                (self.product [
                  2
                  3
                  4
                ]) == 24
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
          stepRange =
            (1 |> self.range 4)
            |> std.test.eq [
              1
              2
              3
              4
            ];
          stepRangeUntil =
            (1 |> self.rangeUntil 4)
            |> std.test.eq [
              1
              2
              3
            ];
          orderableByAndThenBy =
            let
              byAgeThenNameThenId = std.Orderable.chain [
                (self.by (u: u.age))
                (std.String.by (u: u.name))
                (self.by (u: u.id))
              ];
              byAgeThenId = (self.by (u: u.age)).thenBy (self.by (u: u.id));
              users = [
                {
                  age = 30;
                  name = "b";
                  id = 1;
                }
                {
                  age = 20;
                  name = "a";
                  id = 2;
                }
                {
                  age = 30;
                  name = "a";
                  id = 3;
                }
                {
                  age = 30;
                  name = "a";
                  id = 1;
                }
              ];
            in
            (
              (
                users
                |> byAgeThenNameThenId.sort
                |> std.List.map (u: "${toString u.age}:${u.name}:${toString u.id}")
              )
              == [
                "20:a:2"
                "30:a:1"
                "30:a:3"
                "30:b:1"
              ]
              && (
                users
                |> byAgeThenId.sort
                |> std.List.map (u: "${toString u.age}:${toString u.id}")
              )
              == [
                "20:2"
                "30:1"
                "30:1"
                "30:3"
              ]
            )
            |> std.test.ok;
        };
      }
      <| {
        value- = std.Value.Atom "std.Int";
        numeric- = std.Numeric;
        steppable- = std.Steppable;

        compare = std.Ordering.fromCmp;
        inherit (std.cmp) eq lt;
        next = x: std.Option.Some (x |> self.add 1);
        prev = x: std.Option.Some (x |> self.sub 1);
        zero = 0;
        one = 1;
        add = std.doc "Adds `y` to `x` (`x |> Int.add y`)." (y: x: x + y);
        mul = std.doc "Multiplies `x` by `y`." (y: x: x * y);
        neg = x: -x;

        div = std.doc "Safe integer division (`Option.None` on divide by zero)." (
          y: x: y |> std.Option.takeIf (self.ne 0) |> std.Option.map (builtins.div x)
        );
        div' = y: x: x |> self.div y |> std.Option.expect' "Int.div': division by zero";
        mod = std.doc "Safe integer remainder (`Option.None` on divide by zero)." (
          y: x: y |> std.Option.takeIf (self.ne 0) |> std.Option.map (d: x - (builtins.div x d) * d)
        );
        mod' = y: x: x |> self.mod y |> std.Option.expect' "Int.mod': division by zero";
        isEven = x: x |> self.mod' 2 |> self.eq 0;
        isOdd = x: x |> self.mod' 2 |> self.ne 0;
        toString = builtins.toString;
        toFloat = std.doc "Converts an `Int` to a `Float` explicitly (`42 |> Int.toFloat == 42.0`)." (
          x: x + 0.0
        );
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
