{ std, org, ... }:
{
  std.String = {
    value- = std.Value.Basic "std.String";
    empty = "";
    isEmpty = std.cmp.eq std.String.empty;
    join = builtins.concatStringsSep;
    length = builtins.stringLength;
    startsWith = prefix: s: builtins.substring 0 (std.String.length prefix) s == prefix;
    endsWith =
      suffix: s:
      let
        lenS = std.String.length s;
        lenSuffix = std.String.length suffix;
      in
      lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix;
    stripEnd =
      suffix: s:
      let
        lenS = std.String.length s;
        lenSuffix = std.String.length suffix;
      in
      (lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix)
      |> std.Bool.thenSome (builtins.substring 0 (lenS - lenSuffix) s);
    match =
      std.doc
        "Matches an entire string against a POSIX extended regex, returning `Option<[String | org.nixos.nix.Null]>`."
        (pattern: s: builtins.match pattern s |> org.nixos.nix.Null.toOption);
  };
}
