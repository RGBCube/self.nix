{ std }:
std.document ''
  Signed integer contract (`Numeric`, `Steppable`, `Orderable`, `Displayable`, `Describable`, `Sum`/`Product` Reducibles) and integer operations.
''
<| std.define (
  self:
  let
    pow2 =
      62
      |> std.List.generate std.Function.id
      |> std.List.fold [ 1 ] (acc: _: acc ++ [ (acc |> std.List.last' |> self.mul 2) ]);
    maskOf =
      bits:
      bits == 63 |> std.Bool.branch 9223372036854775807 ((pow2 |> std.List.get' bits) |> self.sub 1);
  in
  std.test {
    numeric- = std.test.of' std.Numeric;
    steppable- = std.test.of' std.Steppable;
    displayable- = std.test.of' std.Displayable;
    describable- = std.test.of' std.Describable;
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
      divZeroThrows = 7 |> self.div' 0 |> std.test.throws;
      subtypes =
        (0 |> std.Contract.lte self.NonNegative)
        && !((-1) |> std.Contract.lte self.NonNegative)
        && (1 |> std.Contract.lte self.Positive)
        && !(0 |> std.Contract.lte self.Positive)
        && ((-1) |> std.Contract.lte self.NonZero)
        && !(0 |> std.Contract.lte self.NonZero)
        |> std.test.ok;
      modSafe = 7 |> self.mod 3 |> std.test.eq (std.Option.Some 1);
      modZero = 7 |> self.mod 0 |> std.test.eq std.Option.None;
      negAbs = (-5 |> self.abs) + (3 |> self.neg) |> std.test.eq 2;
      clamp = 15 |> self.clamp 0 10 |> std.test.eq 10;
      parity = (4 |> self.isEven) && (5 |> self.isOdd) |> std.test.ok;
      parseOk = "-42" |> self.parse |> std.test.eq (std.Option.Some (-42));
      parseBad = "042" |> self.parse |> std.test.eq std.Option.None;
      parseThrows = "abc" |> self.parse' |> std.test.throws;
      powGcdLcmBits =
        (2 |> self.pow 10) == 1024
        && (5 |> self.pow 0) == 1
        && (3 |> self.pow 1) == 3
        && (12 |> self.gcd 18) == 6
        && ((-12) |> self.gcd 18) == 6
        && (0 |> self.gcd 7) == 7
        && (0 |> self.gcd 0) == 0
        && (12 |> self.lcm 18) == 36
        && (0 |> self.lcm 5) == 0
        && (6 |> self.bitAnd 3) == 2
        && (6 |> self.bitOr 3) == 7
        && (6 |> self.bitXor 3) == 5
        && (0 |> self.bitNot) == (-1)
        && (5 |> self.bitNot) == (-6)
        && (1 |> self.bitShiftLeft 10) == 1024
        && (1024 |> self.bitShiftRight 10) == 1
        && (7 |> self.divEuclid 3) == std.Option.Some 2
        && (7 |> self.remEuclid 3) == std.Option.Some 1
        && ((-7) |> self.divEuclid' 3) == (-3)
        && ((-7) |> self.remEuclid' 3) == 2
        && (7 |> self.divEuclid' (-3)) == (-2)
        && (7 |> self.remEuclid' (-3)) == 1
        && ((-7) |> self.divEuclid' (-3)) == 3
        && ((-7) |> self.remEuclid' (-3)) == 2
        && (7 |> self.divEuclid 0) == std.Option.None
        && (7 |> self.remEuclid 0) == std.Option.None
        |> std.test.ok;
      radix =
        (255 |> self.toRadix 16) == "ff"
        && (0 |> self.toRadix 16) == "0"
        && ((-10) |> self.toRadix 2) == "-1010"
        && ((-11) |> self.toRadix 2) == "-1011"
        && ((-255) |> self.toRadix 16) == "-ff"
        && ((-1) |> self.toRadix 10) == "-1"
        && (35 |> self.toRadix 36) == "z"
        && ("ff" |> self.parseRadix 16) == std.Option.Some 255
        && ("FF" |> self.parseRadix 16) == std.Option.Some 255
        && ("-1010" |> self.parseRadix 2) == std.Option.Some (-10)
        && ("zz" |> self.parseRadix 16) == std.Option.None
        && ("" |> self.parseRadix 16) == std.Option.None
        && ("ff" |> self.parseRadix' 16) == 255
        |> std.test.ok;
      parseRadixInvalidThrows = "gg" |> self.parseRadix' 16 |> std.test.throws;
      fixedWidthUnsignedAndSigned =
        let
          U8 = self.Unsigned 8;
          U32 = self.Unsigned 32;
          I8 = self.Signed 8;
          I64 = self.Signed 64;
        in
        (0 |> std.Contract.lte U8)
        && (255 |> std.Contract.lte U8)
        && !(256 |> std.Contract.lte U8)
        && !((-1) |> std.Contract.lte U8)
        && (250 |> U8.add 10) == 4
        && (4 |> U8.sub 10) == 250
        && (16 |> U8.mul 16) == 0
        && (0 |> U8.bitNot) == 255
        && (1 |> U8.shiftLeft 7) == 128
        && (128 |> U8.rotateLeft 1) == 1
        && (1 |> U8.rotateRight 1) == 128
        && (1 |> U32.rotateRight 1) == 2147483648
        && (4294967295 |> U32.add 1) == 0
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> U32.fromBytesBE
            |> U32.toBytesBE
          ) == [
            1
            2
            3
            4
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> U32.fromBytesLE
            |> U32.toBytesLE
          ) == [
            1
            2
            3
            4
          ]
        && (127 |> std.Contract.lte I8)
        && ((-128) |> std.Contract.lte I8)
        && !(128 |> std.Contract.lte I8)
        && (127 |> I8.add 1) == (-128)
        && ((-128) |> I8.sub 1) == 127
        && ((-128) |> I8.neg) == (-128)
        && I64.maxBound == 9223372036854775807
        && (0 |> U8.next) == std.Option.Some 1
        && (255 |> U8.next) == std.Option.None
        && (0 |> U8.prev) == std.Option.None
        |> std.test.ok;
      unsignedWidthOutOfRangeThrows = self.Unsigned 64 |> std.test.throws;
      powNegativeThrows = 2 |> self.pow (-1) |> std.test.throws;
      toFloat = 42 |> self.toFloat |> std.test.fits std.Float;
      stepRange =
        1
        |> self.rangeInclusive 4
        |> std.test.eq [
          1
          2
          3
          4
        ];
      stepRangeExclusive =
        1
        |> self.rangeExclusive 4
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
    contract- = std.Contract.Atom "std.Integer";
    numeric- = std.Numeric;
    steppable- = std.Steppable;
    displayable- = std.Displayable;
    describable- = std.Describable;

    NonNegative = std.document "Non-negative integers (`>= 0`)." (
      self |> std.Contract.meet (std.Contract.Bound.gte 0)
    );
    Positive = std.document "Strictly positive integers (`> 0`)." (
      self |> std.Contract.meet (std.Contract.Bound.gt 0)
    );
    NonZero = std.document "Non-zero integers (`!= 0`)." (
      self |> std.Contract.meet (std.Contract.Bound.ne 0)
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
      right: left: right |> std.Option.takeIfBy (self.ne 0) |> std.Option.map (std.__builtins.div left)
    );
    div' = std.Function.Contract self.NonZero std.Function (right: left: std.__builtins.div left right);
    mod = std.document "Safe integer remainder (`Option.None` on divide by zero)." (
      right: left:
      right
      |> std.Option.takeIfBy (self.ne 0)
      |> std.Option.map (divisor: left |> self.sub (left |> self.div' divisor |> self.mul divisor))
    );
    mod' = std.Function.Contract self.NonZero std.Function (
      right: left: left |> self.sub (left |> self.div' right |> self.mul right)
    );
    divEuclid = std.document "Safe Euclidean integer division (`Option.None` on divide by zero)." (
      right: left:
      right
      |> std.Option.takeIfBy (self.ne 0)
      |> std.Option.map (divisor: left |> self.divEuclid' divisor)
    );
    divEuclid' =
      std.document "Euclidean integer division guaranteeing `0 <= remEuclid < |divisor|`."
      <| std.Function.Contract self.NonZero std.Function (
        right: left:
        let
          q = left |> self.div' right;
          r = left |> self.sub (q |> self.mul right);
        in
        r
        |> self.lt 0
        |> std.Bool.branch (right |> self.gt 0 |> std.Bool.branch (q |> self.sub 1) (q |> self.add 1)) q
      );
    remEuclid =
      std.document "Safe Euclidean remainder (`0 <= r < |divisor|`, `Option.None` on divide by zero)."
        (
          right: left:
          right
          |> std.Option.takeIfBy (self.ne 0)
          |> std.Option.map (divisor: left |> self.remEuclid' divisor)
        );
    remEuclid' =
      std.document "Euclidean integer remainder (`0 <= r < |divisor|`)."
      <| std.Function.Contract self.NonZero std.Function (
        right: left: left |> self.sub (left |> self.divEuclid' right |> self.mul right)
      );
    isEven = value: value |> self.mod' 2 |> self.eq 0;
    isOdd = value: value |> self.mod' 2 |> self.ne 0;
    pow =
      std.document "Integer exponentiation by squaring (`base |> std.Integer.pow exponent`, `exponent >= 0`)."
      <| std.Function.Contract self.NonNegative std.Function (
        exponent: base:
        std.Function.fix
          (
            step:
            {
              acc,
              b,
              e,
            }:
            e == 0
            |> std.Bool.branch acc (step {
              acc = self.isOdd e |> std.Bool.branch (acc |> self.mul b) acc;
              b = b |> self.mul b;
              e = e |> self.div' 2;
            })
          )
          {
            acc = 1;
            b = base;
            e = exponent;
          }
      );
    gcd =
      std.document "Greatest common divisor (`a |> std.Integer.gcd b`, always non-negative)."
      <| (
        right: left:
        std.Function.fix
          (
            step:
            { a, b }:
            b == 0
            |> std.Bool.branch a (step {
              a = b;
              b = a |> self.mod' b;
            })
          )
          {
            a = self.abs left;
            b = self.abs right;
          }
      );
    lcm =
      std.document "Least common multiple (`a |> std.Integer.lcm b`, always non-negative)."
      <| (
        right: left:
        left == 0 || right == 0
        |> std.Bool.branch 0 (
          self.abs left |> self.div' (left |> self.gcd right) |> self.mul (self.abs right)
        )
      );
    bitAnd = std.document "Bitwise AND (`left |> std.Integer.bitAnd right`)." (
      right: left: std.__builtins.bitAnd left right
    );
    bitOr = std.document "Bitwise OR (`left |> std.Integer.bitOr right`)." (
      right: left: std.__builtins.bitOr left right
    );
    bitXor = std.document "Bitwise XOR (`left |> std.Integer.bitXor right`)." (
      right: left: std.__builtins.bitXor left right
    );
    bitNot = std.document "Bitwise NOT (64-bit two's complement)." (
      value: std.__builtins.bitXor (-1) value
    );
    bitShiftLeft =
      std.document "Bitwise left shift (`value |> std.Integer.bitShiftLeft shift`, `shift >= 0`)."
      <| std.Function.Contract self.NonNegative std.Function (
        shift: value:
        std.Bool.cond [
          {
            when = shift == 0;
            value = value;
          }
          {
            when = shift |> self.lte 62;
            value = value |> self.mul (pow2 |> std.List.get' shift);
          }
        ] 0
      );
    bitShiftRight =
      std.document "Arithmetic right shift (`value |> std.Integer.bitShiftRight shift`, `shift >= 0`)."
      <| std.Function.Contract self.NonNegative std.Function (
        shift: value:
        std.Bool.cond [
          {
            when = shift == 0;
            value = value;
          }
          {
            when = shift |> self.lte 62;
            value = value |> self.div' (pow2 |> std.List.get' shift);
          }
        ] (value |> self.lt 0 |> std.Bool.branch (-1) 0)
      );
    display = std.__builtins.toString;
    describe = self.display;
    toFloat =
      std.document
        "Converts a `std.Integer` to a `std.Float` explicitly (`42 |> std.Integer.toFloat == 42.0`)."
        (value: value + 0.0);
    toRadix =
      std.document "Formats an integer in base `radix` (`2..36`, lowercase digits)."
      <| std.alias [ "toHexString" ]
      <| (
        let
          digits = "0123456789abcdefghijklmnopqrstuvwxyz" |> std.String.chars;
        in
        std.Function.Contract
          (
            self
            |> std.Contract.meet (std.Contract.Bound.gte 2)
            |> std.Contract.meet (std.Contract.Bound.lte 36)
          )
          std.Function
          (
            radix: value:
            std.Bool.cond
              [
                {
                  when = value == 0;
                  value = "0";
                }
                {
                  when = value |> self.lt 0;
                  value =
                    let
                      d = value |> self.remEuclid' radix;
                      last = d == 0 |> std.Bool.branch 0 (radix |> self.sub d);
                      rest =
                        value
                        |> self.add last
                        |> self.div' radix
                        |> self.neg;
                      lastDigit = digits |> std.List.get' last;
                    in
                    rest == 0 |> std.Bool.branch "-${lastDigit}" "-${self.toRadix radix rest}${lastDigit}";
                }
              ]
              (
                std.Function.fix (
                  step: n: acc:
                  n == 0
                  |> std.Bool.branch acc (
                    step (n |> self.div' radix) "${digits |> std.List.get' (n |> self.mod' radix)}${acc}"
                  )
                ) value ""
              )
          )
      );
    parse = std.document "Parses a base-10 integer string into `Option<Integer>`." (
      text:
      text
      |> std.Contract.check std.String
      |> std.Option.flatMap (std.String.match "-?(0|[1-9][0-9]*)")
      |> std.Option.map (std.Function.const (std.Json.decode' text))
    );
    parse' =
      text:
      text
      |> self.parse
      |> std.Option.expect' "std.Integer.parse': invalid integer '${std.Contract.describe text}'";
    parseRadix =
      std.document "Parses an integer string in base `radix` (`2..36`, case-insensitive, optional leading `-`) into `Option Integer`."
      <| std.alias [ "fromHexString" ]
      <| (
        let
          digitTable =
            "0123456789abcdefghijklmnopqrstuvwxyz"
            |> std.String.chars
            |> std.List.toListWithKey
            |> std.List.map (
              { key, value }:
              {
                name = value;
                value = key;
              }
            )
            |> std.Attrs.fromEntries;
        in
        std.Function.Contract
          (
            self
            |> std.Contract.meet (std.Contract.Bound.gte 2)
            |> std.Contract.meet (std.Contract.Bound.lte 36)
          )
          std.Function
          (
            radix: text:
            text
            |> std.Contract.check std.String
            |> std.Option.flatMap (
              raw:
              let
                negative = raw |> std.String.startsWith "-";
                body =
                  raw
                  |> std.String.stripStart "-"
                  |> std.Option.unwrapOr raw
                  |> std.String.toLower;
              in
              !std.String.isEmpty body
              |> std.Bool.thenSome body
              |> std.Option.flatMap (
                digits:
                digits
                |> std.String.chars
                |> std.List.traverse std.Option (
                  char: digitTable |> std.Attrs.get char |> std.Option.filter (d: d |> self.lt radix)
                )
                |> std.Option.map (
                  values:
                  values
                  |> std.List.fold 0 (acc: digit: acc |> self.mul radix |> self.add digit)
                  |> std.Function.applyIf negative self.neg
                )
              )
            )
          )
      );
    parseRadix' =
      radix: text:
      text
      |> self.parseRadix radix
      |> std.Option.expect' "std.Integer.parseRadix': invalid base-${self.display radix} integer '${std.Contract.describe text}'";

    Unsigned =
      std.document "Fixed-width unsigned integer contract & wrapping arithmetic for any bit width `1..63` (`std.Integer.Unsigned bits`, e.g. `Unsigned 8`, `Unsigned 16`, `Unsigned 32`)."
      <| std.alias [
        "U"
        "u8"
        "u16"
        "u32"
      ]
      <|
        std.Function.Contract
          (
            self
            |> std.Contract.meet (std.Contract.Bound.gte 1)
            |> std.Contract.meet (std.Contract.Bound.lte 63)
          )
          std.Any
          (
            bits:
            let
              mask = maskOf bits;
              wrap = value: value |> self.bitAnd mask;
              byteAligned = bits |> self.mod' 8 |> self.eq 0;
              byteCount = bits |> self.div' 8;
            in
            std.object (
              std.define (
                uSelf:
                {
                  contract- =
                    self
                    |> std.Contract.meet (std.Contract.Bound.gte 0)
                    |> std.Contract.meet (std.Contract.Bound.lte mask);
                  bounded- = std.Bounded;
                  steppable- = std.Steppable;
                  displayable- = std.Displayable;
                  describable- = std.Describable;

                  inherit bits mask wrap;
                  minBound = 0;
                  maxBound = mask;
                  inherit (self)
                    compare
                    eq
                    lt
                    display
                    describe
                    ;
                  next = value: value |> self.lt mask |> std.Bool.thenSome (value |> self.add 1);
                  prev = value: value |> self.gt 0 |> std.Bool.thenSome (value |> self.sub 1);

                  add = right: left: left |> self.add right |> wrap;
                  sub = right: left: left |> self.sub right |> wrap;
                  mul = right: left: left |> self.mul right |> wrap;
                  bitAnd = right: left: left |> self.bitAnd right |> wrap;
                  bitOr = right: left: left |> self.bitOr right |> wrap;
                  bitXor = right: left: left |> self.bitXor right |> wrap;
                  bitNot = value: value |> self.bitXor mask;
                  shiftLeft =
                    shift: value:
                    shift |> self.gte bits |> std.Bool.branch 0 (value |> self.bitShiftLeft shift |> wrap);
                  shiftRight =
                    shift: value:
                    shift |> self.gte bits |> std.Bool.branch 0 (value |> wrap |> self.bitShiftRight shift);
                  rotateLeft =
                    shift: value:
                    let
                      s = shift |> self.remEuclid' bits;
                    in
                    (value |> uSelf.shiftLeft s) |> self.bitOr (value |> uSelf.shiftRight (bits |> self.sub s));
                  rotateRight =
                    shift: value:
                    let
                      s = shift |> self.remEuclid' bits;
                    in
                    (value |> uSelf.shiftRight s) |> self.bitOr (value |> uSelf.shiftLeft (bits |> self.sub s));
                }
                // (
                  byteAligned
                  |> std.Bool.thenAttrs {
                    fromBytesBE =
                      bytes:
                      bytes
                      |> std.List.fold 0 (acc: byte: acc |> self.mul 256 |> self.add (byte |> self.bitAnd 255))
                      |> std.throwIf (
                        (bytes |> std.List.length) != byteCount
                      ) "std.Integer.Unsigned ${self.display bits}: expected ${self.display byteCount} bytes";
                    toBytesBE =
                      value:
                      byteCount
                      |> std.List.generate (
                        index:
                        value
                        |> uSelf.shiftRight (
                          byteCount
                          |> self.sub 1
                          |> self.sub index
                          |> self.mul 8
                        )
                        |> self.bitAnd 255
                      );
                    fromBytesLE = bytes: bytes |> std.List.reverse |> uSelf.fromBytesBE;
                    toBytesLE = value: value |> uSelf.toBytesBE |> std.List.reverse;
                  }
                )
              )
            )
          );

    Signed =
      std.document "Fixed-width signed two's-complement integer contract & wrapping arithmetic for any bit width `1..64` (`std.Integer.Signed bits`, e.g. `Signed 8`, `Signed 32`, `Signed 64`)."
      <| std.alias [
        "I"
        "i8"
        "i16"
        "i32"
        "i64"
      ]
      <|
        std.Function.Contract
          (
            self
            |> std.Contract.meet (std.Contract.Bound.gte 1)
            |> std.Contract.meet (std.Contract.Bound.lte 64)
          )
          std.Any
          (
            bits:
            let
              minBound =
                bits == 64
                |> std.Bool.branch (self.sub 1 (-9223372036854775807)) (
                  self.neg (pow2 |> std.List.get' (bits |> self.sub 1))
                );
              maxBound =
                bits == 64
                |> std.Bool.branch 9223372036854775807 ((pow2 |> std.List.get' (bits |> self.sub 1)) |> self.sub 1);
              wrap =
                bits == 64
                |> std.Bool.branch std.Function.id (
                  let
                    mask = maskOf bits;
                    half = pow2 |> std.List.get' (bits |> self.sub 1);
                  in
                  value:
                  let
                    masked = value |> self.bitAnd mask;
                  in
                  masked |> self.gte half |> std.Bool.branch (masked |> self.sub half |> self.sub half) masked
                );
            in
            std.object {
              contract- =
                self
                |> std.Contract.meet (std.Contract.Bound.gte minBound)
                |> std.Contract.meet (std.Contract.Bound.lte maxBound);
              bounded- = std.Bounded;
              steppable- = std.Steppable;
              displayable- = std.Displayable;
              describable- = std.Describable;

              inherit
                bits
                minBound
                maxBound
                wrap
                ;
              inherit (self)
                compare
                eq
                lt
                display
                describe
                ;
              next = value: value |> self.lt maxBound |> std.Bool.thenSome (value |> self.add 1);
              prev = value: value |> self.gt minBound |> std.Bool.thenSome (value |> self.sub 1);

              add = right: left: left |> self.add right |> wrap;
              sub = right: left: left |> self.sub right |> wrap;
              mul = right: left: left |> self.mul right |> wrap;
              neg = value: value |> self.neg |> wrap;
            }
          );
  }
)
