{ std, ... }:
{
  std.Float =
    std.doc ''
      Floating-point number value (`Numeric`, `Orderable`, `Sum`/`Product` Reducibles) and floating-point operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        numeric- = std.test.specOf std.Numeric;
        target = self;
        values = [
          (-1.5)
          0.0
          0.5
          1.0
          2.0
        ];

        cases = {
          disjointFromInt = (self |> std.Value.disjoint std.Int) |> std.test.ok;
          divSafe = (5.0 |> self.div 2.0) |> std.test.eq (std.Option.Some 2.5);
          divZero = (5.0 |> self.div 0.0) |> std.test.eq std.Option.None;
          divZeroThrows = std.test.throws (5.0 |> self.div' 0.0);
          parseOk = ("-3.25" |> self.parse) |> std.test.eq (std.Option.Some (-3.25));
          parseSci = ("1.5e2" |> self.parse) |> std.test.eq (std.Option.Some 150.0);
          parseRejectsInt = ("42" |> self.parse) |> std.test.eq std.Option.None;
          parseThrows = std.test.throws ("abc" |> self.parse');
          floorCeil = ((2.7 |> self.floor) == 2 && (2.3 |> self.ceil) == 3) |> std.test.ok;
        };
      }
      <| {
        value- = std.Value.Atom "std.Float";
        numeric- = std.Numeric;

        compare = std.Ordering.fromCmp;
        inherit (std.cmp) eq lt;
        zero = 0.0;
        one = 1.0;
        add = y: x: x + y;
        mul = y: x: x * y;
        neg = x: -x;

        div = y: x: y |> std.Option.takeIf (self.ne 0.0) |> std.Option.map (d: x / d);
        div' = y: x: x |> self.div y |> std.Option.expect' "Float.div': division by zero";
        floor = std.doc "Rounds a `Float` down to the nearest `Int`." builtins.floor;
        ceil = std.doc "Rounds a `Float` up to the nearest `Int`." builtins.ceil;
        toString = builtins.toString;
        parse =
          std.doc
            "Parses a base-10 floating-point string (requiring decimal or exponent) into `Option<Float>`."
            (
              s:
              (s |> std.Value.lte std.String)
              |> std.Bool.thenSome s
              |> std.Option.flatMap (
                std.String.match "-?(0|[1-9][0-9]*)(\\.[0-9]+([eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+)"
              )
              |> std.Option.map (std.Function.const (std.Json.decode' s))
            );
        parse' = s: s |> self.parse |> std.Option.expect' "Float.parse': invalid float '${toString s}'";
      }
    );
}
