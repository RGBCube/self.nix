{ std, ... }:
{
  std.Bool = std.object (
    { self, std, ... }:
    {
      branch = std.doc "Pipe-last conditional (`cond |> Bool.branch consequence alternative`)." (
        consequence: alternative: cond:
        if cond then consequence else alternative
      );
      not = self.branch false true;
      toString = std.doc "Converts a boolean to `\"true\"` or `\"false\"` (unlike Nix's `toString`)." (
        self.branch "true" "false"
      );
      thenSome = value: self.branch (std.Option.Some value) std.Option.None;
      thenString = s: self.branch s "";
      thenList = value: self.branch (std.List.pure value) std.List.empty;
      thenAttrs = attrs: self.branch attrs { };
    }
  );
}
