{ std, ... }:
{
  std.Int =
    std.doc ''
      Signed integer type and arithmetic operations.
    ''
    <| (
      std.Type "std.Int" builtins.isInt
      // {
        add = std.doc "Adds `y` to `x` (`x |> Int.add y`)." (y: x: x + y);
        sub = std.doc "Subtracts `y` from `x` (`x |> Int.sub y`)." (y: x: x - y);
        mul = std.doc "Multiplies `x` by `y`." (y: x: x * y);
        div = std.doc "Safe integer division (`Option.None` on divide by zero)." (
          y: x: (y != 0) |> std.Bool.thenSome (builtins.div x y)
        );
        div' = y: x: x |> std.Int.div y |> std.Option.expect' "Int.div': division by zero";
        mod = std.doc "Safe integer remainder (`Option.None` on divide by zero)." (
          y: x: (y != 0) |> std.Bool.thenSome (x - (builtins.div x y) * y)
        );
        mod' = y: x: x |> std.Int.mod y |> std.Option.expect' "Int.mod': division by zero";
        neg = x: -x;
        abs = x: if x < 0 then -x else x;
        min = y: x: if x < y then x else y;
        max = y: x: if x > y then x else y;
        clamp =
          lo: hi: x:
          x |> std.Int.max lo |> std.Int.min hi;
        isEven = x: (x |> std.Int.mod' 2) == 0;
        isOdd = x: (x |> std.Int.mod' 2) != 0;
        toString = builtins.toString;
        parse = std.doc "Parses a base-10 integer string into `Option<Int>`." (
          s:
          (builtins.isString s && builtins.match "-?(0|[1-9][0-9]*)" s != null)
          |> std.Bool.thenSome (builtins.fromJSON s)
        );
        parse' = s: s |> std.Int.parse |> std.Option.expect' "Int.parse': invalid integer '${toString s}'";
      }
    );
}
