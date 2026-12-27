{ std, ... }:
{
  std.Float =
    std.doc ''
      Floating-point number type.
    ''
    <| std.Type "std.Float" builtins.isFloat;
}
