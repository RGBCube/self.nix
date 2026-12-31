{ std }:
std.document ''
  Floating-point number contract (`Numeric`, `Orderable`, `Displayable`, `Describable`, `Sum`/`Product` Reducibles) and floating-point operations.
''
<| std.define (
  self:
  std.test {
    numeric- = std.test.of' std.Numeric;
    displayable- = std.test.of' std.Displayable;
    describable- = std.test.of' std.Describable;
    target = self;
    values = [
      (-1.5)
      0.0
      0.5
      1.0
      2.0
    ];

    cases = {
      disjointFromInteger = self |> std.Contract.disjoint std.Integer |> std.test.ok;
      divSafe = 5.0 |> self.div 2.0 |> std.test.eq (std.Option.Some 2.5);
      divZero = 5.0 |> self.div 0.0 |> std.test.eq std.Option.None;
      divZeroThrows = 5.0 |> self.div' 0.0 |> std.test.throws;
      parseOk = "-3.25" |> self.parse |> std.test.eq (std.Option.Some (-3.25));
      parseSci = "1.5e2" |> self.parse |> std.test.eq (std.Option.Some 150.0);
      parseRejectsInteger = "42" |> self.parse |> std.test.eq std.Option.None;
      parseThrows = "abc" |> self.parse' |> std.test.throws;
      floorCeilTruncRound =
        (2.7 |> self.floor) == 2
        && (2.3 |> self.ceil) == 3
        && (2.7 |> self.trunc) == 2
        && ((-2.7) |> self.trunc) == (-2)
        && (2.3 |> self.round) == 2
        && (2.5 |> self.round) == 3
        && ((-2.3) |> self.round) == (-2)
        && ((-2.5) |> self.round) == (-3)
        |> std.test.ok;
    };
  }
  <| {
    contract- = std.Contract.Atom "std.Float";
    numeric- = std.Numeric;
    displayable- = std.Displayable;
    describable- = std.Describable;

    NonZero = std.document "Non-zero floats (`!= 0.0`)." (
      self |> std.Contract.meet (std.Contract.Bound.ne 0.0)
    );

    compare = std.Ordering.fromCompare;
    inherit (std.cmp) eq lt;
    zero = 0.0;
    one = 1.0;
    add = right: left: std.__builtins.add left right;
    mul = right: left: std.__builtins.mul left right;
    neg = value: -value;

    div =
      right: left: right |> std.Option.takeIfBy (self.ne 0.0) |> std.Option.map (std.__builtins.div left);
    div' = std.Function.Contract self.NonZero std.Function (right: left: std.__builtins.div left right);
    floor = std.document "Rounds a `std.Float` down toward `-∞` to the nearest `std.Integer`." std.__builtins.floor;
    ceil = std.document "Rounds a `std.Float` up toward `+∞` to the nearest `std.Integer`." std.__builtins.ceil;
    trunc = std.document "Truncates a `std.Float` toward zero to a `std.Integer`." (
      value: value |> self.lt 0.0 |> std.Bool.branch (self.ceil value) (self.floor value)
    );
    round =
      std.document "Rounds a `std.Float` to the nearest `std.Integer` (ties away from zero)."
        (
          value:
          value
          |> self.lt 0.0
          |> std.Bool.branch (self.ceil (value |> self.sub 0.5)) (self.floor (value |> self.add 0.5))
        );
    display = std.__builtins.toString;
    describe = self.display;
    parse =
      std.document
        "Parses a base-10 floating-point string (requiring decimal or exponent) into `Option<Float>`."
        (
          text:
          text
          |> std.Contract.check std.String
          |> std.Option.flatMap (
            std.String.match "-?(0|[1-9][0-9]*)(\\.[0-9]+([eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+)"
          )
          |> std.Option.map (std.Function.const (std.Json.decode' text))
        );
    parse' =
      text:
      text
      |> self.parse
      |> std.Option.expect' "std.Float.parse': invalid float '${std.Contract.describe text}'";
  }
)
