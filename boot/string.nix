{ std, ... }:
{
  std.String = std.object (
    { self, std, ... }:
    {
      empty = "";
      isEmpty = std.cmp.eq self.empty;
      join = builtins.concatStringsSep;
      length = builtins.stringLength;
      startsWith = prefix: s: builtins.substring 0 (self.length prefix) s == prefix;
      endsWith =
        suffix: s:
        let
          lenS = self.length s;
          lenSuffix = self.length suffix;
        in
        lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix;
      stripEnd =
        suffix: s:
        let
          lenS = self.length s;
          lenSuffix = self.length suffix;
        in
        (lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix)
        |> std.Bool.thenSome (builtins.substring 0 (lenS - lenSuffix) s);
    }
  );
}
