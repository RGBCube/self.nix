{ std }:
std.document ''
  Signed integer type (`Numeric`, `Steppable`, `Orderable`, `Displayable`, `Describable`, `Sum`/`Product` Reducibles) and integer operations.
''
<| std.define (
  self:
  std.test.suite {
    numeric- = std.test.spec.of' std.Numeric;
    steppable- = std.test.spec.of' std.Steppable;
    displayable- = std.test.spec.of' std.Displayable;
    describable- = std.test.spec.of' std.Describable;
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
        10
        |> self.add 5
        |> self.sub 3
        |> self.mul 2
        |> std.test.eq 24;
      sumProduct =
        self.sum [
          1
          2
          3
          4
        ] == 10
        &&
          self.product [
            2
            3
            4
          ] == 24
        |> std.test.ok;
      divSafe = 7 |> self.div 2 |> std.test.eq (std.Option.Some 3);
      divZero = 7 |> self.div 0 |> std.test.eq std.Option.None;
      divZeroThrows = std.test.throws (7 |> self.div' 0);
      subtypes =
        (0 |> std.Value.lte self.NonNegative)
        && !((-1) |> std.Value.lte self.NonNegative)
        && (1 |> std.Value.lte self.Positive)
        && !(0 |> std.Value.lte self.Positive)
        && ((-1) |> std.Value.lte self.NonZero)
        && !(0 |> std.Value.lte self.NonZero)
        |> std.test.ok;
      modSafe = 7 |> self.mod 3 |> std.test.eq (std.Option.Some 1);
      modZero = 7 |> self.mod 0 |> std.test.eq std.Option.None;
      negAbs = (-5 |> self.abs) + (3 |> self.neg) |> std.test.eq 2;
      clamp = 15 |> self.clamp 0 10 |> std.test.eq 10;
      parity = (4 |> self.isEven) && (5 |> self.isOdd) |> std.test.ok;
      parseOk = "-42" |> self.parse |> std.test.eq (std.Option.Some (-42));
      parseBad = "042" |> self.parse |> std.test.eq std.Option.None;
      parseThrows = std.test.throws ("abc" |> self.parse');
      toFloat = 42 |> self.toFloat |> std.test.fits std.Float;
      stepRange =
        1
        |> self.range 4
        |> std.test.eq [
          1
          2
          3
          4
        ];
      stepRangeUntil =
        1
        |> self.rangeUntil 4
        |> std.test.eq [
          1
          2
          3
        ];
      orderableByAndThenBy =
        let
          byAgeThenNameThenId = std.Orderable.chain [
            (self.by (user: user.age))
            (std.String.by (user: user.name))
            (self.by (user: user.id))
          ];
          byAgeThenId = (self.by (user: user.age)).thenBy (self.by (user: user.id));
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
          users
          |> byAgeThenNameThenId.sort
          |> std.List.map (user: "${self.display user.age}:${user.name}:${self.display user.id}")
        ) == [
          "20:a:2"
          "30:a:1"
          "30:a:3"
          "30:b:1"
        ]
        &&
          (
            users |> byAgeThenId.sort |> std.List.map (user: "${self.display user.age}:${self.display user.id}")
          ) == [
            "20:2"
            "30:1"
            "30:1"
            "30:3"
          ]
        |> std.test.ok;
    };
  }
  <| {
    value- = std.Value.Atom "std.Integer";
    numeric- = std.Numeric;
    steppable- = std.Steppable;
    displayable- = std.Displayable;
    describable- = std.Describable;

    NonNegative = std.document "Non-negative integers (`>= 0`)." (
      self |> std.Value.meet (std.Value.Bound.gte 0)
    );
    Positive = std.document "Strictly positive integers (`> 0`)." (
      self |> std.Value.meet (std.Value.Bound.gt 0)
    );
    NonZero = std.document "Non-zero integers (`!= 0`)." (
      self |> std.Value.meet (std.Value.Bound.ne 0)
    );

    compare = std.Ordering.fromCompare;
    inherit (std.cmp) eq lt;
    next = value: std.Option.Some (value |> self.add 1);
    prev = value: std.Option.Some (value |> self.sub 1);
    zero = 0;
    one = 1;
    add = std.document "Adds `right` to `left` (`left |> std.Integer.add right`)." (
      right: left: std.__builtins.add left right
    );
    mul = std.document "Multiplies `left` by `right`." (right: left: std.__builtins.mul left right);
    neg = value: -value;

    div = std.document "Safe integer division (`Option.None` on divide by zero)." (
      right: left: right |> std.Option.takeIf (self.ne 0) |> std.Option.map (std.__builtins.div left)
    );
    div' = std.Function.of self.NonZero std.Function (right: left: std.__builtins.div left right);
    mod = std.document "Safe integer remainder (`Option.None` on divide by zero)." (
      right: left:
      right
      |> std.Option.takeIf (self.ne 0)
      |> std.Option.map (divisor: left |> self.sub (left |> self.div' divisor |> self.mul divisor))
    );
    mod' = std.Function.of self.NonZero std.Function (
      right: left: left |> self.sub (left |> self.div' right |> self.mul right)
    );
    isEven = value: value |> self.mod' 2 |> self.eq 0;
    isOdd = value: value |> self.mod' 2 |> self.ne 0;
    display = std.__builtins.toString;
    describe = self.display;
    toFloat =
      std.document
        "Converts a `std.Integer` to a `std.Float` explicitly (`42 |> std.Integer.toFloat == 42.0`)."
        (value: value + 0.0);
    parse = std.document "Parses a base-10 integer string into `Option<Integer>`." (
      text:
      text
      |> std.Value.lte std.String
      |> std.Bool.thenSome text
      |> std.Option.flatMap (std.String.match "-?(0|[1-9][0-9]*)")
      |> std.Option.map (std.Function.const (std.Json.decode' text))
    );
    parse' =
      text:
      text
      |> self.parse
      |> std.Option.expect' "std.Integer.parse': invalid integer '${std.Value.describe text}'";
  }
)
