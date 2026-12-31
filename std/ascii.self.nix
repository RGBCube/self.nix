{ std }:
std.document ''
  Explicit ASCII string predicates and byte conversions (`isAscii`, `isDigit`, `isHexDigit`, `isOctalDigit`, `isAlpha`, `isAlphanumeric`, `isUpper`, `isLower`, `isWhitespace`, `isControl`, `isPrintable`, `toByte`, `fromByte`), kept separate from `std.String` so `std` remains Unicode-first.
''
<| std.define (
  self:
  let
    hexDigits = "0123456789abcdef" |> std.String.chars;
    byteToChar =
      byte:
      let
        hi = hexDigits |> std.List.get' (byte |> std.Integer.div' 16);
        lo = hexDigits |> std.List.get' (byte |> std.Integer.mod' 16);
      in
      std.Json.decode' "\"\\u00${hi}${lo}\"";
    # Nix strings cannot contain NUL (0x00); ASCII table covers 0x01..0x7F.
    asciiChars = 1 |> std.Integer.rangeInclusive 127 |> std.List.map byteToChar;
    charToByteTable =
      asciiChars
      |> std.List.toListWithKey
      |> std.List.map (
        { key, value }:
        {
          name = value;
          value = key |> std.Integer.add 1;
        }
      )
      |> std.Attrs.fromEntries;
    matches = pattern: text: !(text |> std.String.match pattern |> std.Option.isEmpty);
  in
  std.test {
    predicates =
      ("hello 123\n\t" |> self.isAscii)
      && ("" |> self.isAscii)
      && !("café" |> self.isAscii)
      && ("0123456789" |> self.isDigit)
      && !("" |> self.isDigit)
      && !("12a" |> self.isDigit)
      && ("09afAF" |> self.isHexDigit)
      && !("09ag" |> self.isHexDigit)
      && ("0755" |> self.isOctalDigit)
      && !("078" |> self.isOctalDigit)
      && ("abcXYZ" |> self.isAlpha)
      && !("abc1" |> self.isAlpha)
      && ("abcXYZ09" |> self.isAlphanumeric)
      && !("abc_1" |> self.isAlphanumeric)
      && ("ABC" |> self.isUpper)
      && !("ABc" |> self.isUpper)
      && ("abc" |> self.isLower)
      && !("abC" |> self.isLower)
      && (" \t\r\n" |> self.isWhitespace)
      && !(" a" |> self.isWhitespace)
      && ("hello ~!" |> self.isPrintable)
      && !("hello\n" |> self.isPrintable)
      && ("\n\t" |> self.isControl)
      && !("a" |> self.isControl)
      |> std.test.ok;
    byteRoundtrip =
      ("A" |> self.toByte) == std.Option.Some 65
      && (65 |> self.fromByte) == std.Option.Some "A"
      && ("\n" |> self.toByte) == std.Option.Some 10
      && (10 |> self.fromByte) == std.Option.Some "\n"
      && ("AB" |> self.toByte) == std.Option.None
      && ("é" |> self.toByte) == std.Option.None
      && (0 |> self.fromByte) == std.Option.None
      && (128 |> self.fromByte) == std.Option.None
      |> std.test.ok;
  }
  <| {
    isAscii =
      std.document "Returns whether every character in `text` is 7-bit ASCII (vacuously true for `\"\"`)."
      <| (text: text |> std.String.chars |> std.List.all (char: charToByteTable |> std.Attrs.containsKey char));

    isDigit = std.document "Returns whether `text` is non-empty and consists only of ASCII digits (`0-9`)." (
      matches "[0-9]+"
    );

    isHexDigit =
      std.document "Returns whether `text` is non-empty and consists only of ASCII hex digits (`0-9`, `a-f`, `A-F`)."
        (matches "[0-9a-fA-F]+");

    isOctalDigit =
      std.document "Returns whether `text` is non-empty and consists only of ASCII octal digits (`0-7`)."
        (matches "[0-7]+");

    isAlpha =
      std.document "Returns whether `text` is non-empty and consists only of ASCII letters (`A-Z`, `a-z`)."
        (matches "[A-Za-z]+");

    isAlphanumeric =
      std.document "Returns whether `text` is non-empty and consists only of ASCII letters or digits."
        (matches "[A-Za-z0-9]+");

    isUpper =
      std.document "Returns whether `text` is non-empty and consists only of ASCII uppercase letters (`A-Z`)."
        (matches "[A-Z]+");

    isLower =
      std.document "Returns whether `text` is non-empty and consists only of ASCII lowercase letters (`a-z`)."
        (matches "[a-z]+");

    isWhitespace =
      std.document "Returns whether `text` is non-empty and consists only of ASCII whitespace (` `, `\\t`, `\\r`, `\\n`)."
        (matches "[ \t\r\n]+");

    isPrintable =
      std.document "Returns whether `text` is non-empty and consists only of printable ASCII characters (`0x20..0x7E`)."
        (matches "[ -~]+");

    isControl =
      std.document "Returns whether `text` is non-empty and consists only of ASCII control characters (`0x01..0x1F`, `0x7F`)."
      <| (
        text:
        !std.String.isEmpty text
        && (
          text
          |> std.String.chars
          |> std.List.all (
            char:
            charToByteTable
            |> std.Attrs.get char
            |> std.Option.mapOr false (byte: (byte |> std.Integer.lt 32) || byte == 127)
          )
        )
      );

    toByte =
      std.document "Converts a single ASCII character (`0x01..0x7F`) to its byte value as `Option Integer`."
      <| (char: charToByteTable |> std.Attrs.get char);

    fromByte =
      std.document "Converts an ASCII byte value (`1..127`) to a 1-character string as `Option String`."
      <| (
        byte:
        (byte |> std.Integer.gte 1) && (byte |> std.Integer.lte 127)
        |> std.Bool.thenSome (asciiChars |> std.List.get' (byte |> std.Integer.sub 1))
      );
  }
)
