{ std }:
std.document ''
  Floating-point number value (`Numeric`, `Orderable`, `Displayable`, `Describable`, `Sum`/`Product` Reducibles) and floating-point operations.
''
<| std.define (
  self:
  std.test.suite {
    numeric- = std.test.spec.of' std.Numeric;
    displayable- = std.test.spec.of' std.Displayable;
    describable- = std.test.spec.of' std.Describable;
    target = self;
    values = [
      (-1.5)
      0.0
      0.5
      1.0
      2.0
    ];

    cases = {
      disjointFromInteger = self |> std.Value.disjoint std.Integer |> std.test.ok;
      divSafe = 5.0 |> self.div 2.0 |> std.test.eq (std.Option.Some 2.5);
      divZero = 5.0 |> self.div 0.0 |> std.test.eq std.Option.None;
      divZeroThrows = std.test.throws (5.0 |> self.div' 0.0);
      parseOk = "-3.25" |> self.parse |> std.test.eq (std.Option.Some (-3.25));
      parseSci = "1.5e2" |> self.parse |> std.test.eq (std.Option.Some 150.0);
      parseRejectsInteger = "42" |> self.parse |> std.test.eq std.Option.None;
      parseThrows = std.test.throws ("abc" |> self.parse');
      floorCeil = (2.7 |> self.floor) == 2 && (2.3 |> self.ceil) == 3 |> std.test.ok;
    };
  }
  <| {
    value- = std.Value.Atom "std.Float";
    numeric- = std.Numeric;
    displayable- = std.Displayable;
    describable- = std.Describable;

    NonZero = std.document "Non-zero floats (`!= 0.0`)." (
      self |> std.Value.meet (std.Value.Bound.ne 0.0)
    );

    compare = std.Ordering.fromCompare;
    inherit (std.cmp) eq lt;
    zero = 0.0;
    one = 1.0;
    add = right: left: std.__builtins.add left right;
    mul = right: left: std.__builtins.mul left right;
    neg = value: -value;

    div =
      right: left: right |> std.Option.takeIf (self.ne 0.0) |> std.Option.map (std.__builtins.div left);
    div' = std.Function.of self.NonZero std.Function (right: left: std.__builtins.div left right);
    floor = std.document "Rounds a `std.Float` down to the nearest `std.Integer`." std.__builtins.floor;
    ceil = std.document "Rounds a `std.Float` up to the nearest `std.Integer`." std.__builtins.ceil;
    display = std.__builtins.toString;
    describe = self.display;
    parse =
      std.document
        "Parses a base-10 floating-point string (requiring decimal or exponent) into `Option<Float>`."
        (
          text:
          text
          |> std.Value.lte std.String
          |> std.Bool.thenSome text
          |> std.Option.flatMap (
            std.String.match "-?(0|[1-9][0-9]*)(\\.[0-9]+([eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+)"
          )
          |> std.Option.map (std.Function.const (std.Json.decode' text))
        );
    parse' =
      text:
      text
      |> self.parse
      |> std.Option.expect' "std.Float.parse': invalid float '${std.Value.describe text}'";
  }
)
