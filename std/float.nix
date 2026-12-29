{ std, ... }:
{
  std.Float =
    std.doc ''
      Floating-point number value (`Ord`, `Sum`/`Product` Monoids) and arithmetic/parsing operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        ord- = std.test.specOf std.Ord;
        target = self;
        values = [
          (-1.5)
          0.0
          2.5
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
        ord- = std.Ord;

        compare = std.Ordering.fromCmp;
        add = y: x: x + y;
        sub = y: x: x - y;
        mul = y: x: x * y;
        div = y: x: (y != 0.0) |> std.Bool.thenSome (x / y);
        div' = y: x: x |> self.div y |> std.Option.expect' "Float.div': division by zero";
        neg = x: -x;
        abs = x: if x < 0.0 then -x else x;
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

        Sum =
          std.doc "Additive float Monoid (`empty = 0.0`, `append = +`)."
          <| std.object (
            { self, std, ... }:
            std.test.suite {
              monoid- = std.test.specOf std.Monoid;
              target = self;
              values = [
                0.0
                1.5
                2.5
              ];
            }
            <| {
              monoid- = std.Monoid;
              empty = 0.0;
              append = y: x: x + y;
            }
          );

        Product =
          std.doc "Multiplicative float Monoid (`empty = 1.0`, `append = *`)."
          <| std.object (
            { self, std, ... }:
            std.test.suite {
              monoid- = std.test.specOf std.Monoid;
              target = self;
              values = [
                1.0
                2.0
                0.5
              ];
            }
            <| {
              monoid- = std.Monoid;
              empty = 1.0;
              append = y: x: x * y;
            }
          );
      }
    );
}
