{ std, ... }:
{
  std.Bool =
    std.doc ''
      Boolean type and pipe-last boolean helpers (`not`, `toString`, `thenSome`, `thenString`, `thenList`, `thenAttrs`).
    ''
    <| (
      std.Type "std.Bool" builtins.isBool
      // {
        not = cond: !cond;
        toString = std.doc "Converts a boolean to `\"true\"` or `\"false\"` (unlike Nix's `toString`)." (
          cond: if cond then "true" else "false"
        );
        thenSome = value: cond: if cond then std.Option.Some value else std.Option.None;
        thenString = s: cond: if cond then s else "";
        thenList = value: cond: if cond then std.List.once value else std.List.empty;
        thenAttrs = attrs: cond: if cond then attrs else { };
      }
    );
}
