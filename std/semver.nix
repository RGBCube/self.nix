{ std, ... }:
let
  cmpVal =
    a: b:
    if a < b then
      -1
    else if a > b then
      1
    else
      0;

  isNumericId = s: (s |> std.String.match "0|[1-9][0-9]*") |> std.Type.memberOf std.Option.Some;
  isValidPreId =
    s:
    (s |> std.String.match "0|[1-9][0-9]*|[0-9]*[A-Za-z-][0-9A-Za-z-]*")
    |> std.Type.memberOf std.Option.Some;
  isValidBuildId = s: (s |> std.String.match "[0-9A-Za-z-]+") |> std.Type.memberOf std.Option.Some;

  cmpIdent =
    a: b:
    let
      aNum = isNumericId a;
      bNum = isNumericId b;
    in
    if aNum && bNum then
      cmpVal (builtins.fromJSON a) (builtins.fromJSON b)
    else if aNum then
      -1
    else if bNum then
      1
    else
      cmpVal a b;

  cmpPrerelease =
    a: b:
    if std.List.isEmpty a && std.List.isEmpty b then
      0
    else if std.List.isEmpty a then
      1
    else if std.List.isEmpty b then
      -1
    else
      a
      |> std.List.zipWith cmpIdent b
      |> std.List.find (std.cmp.ne 0)
      |> std.Option.unwrapOr (cmpVal (std.List.length a) (std.List.length b));

  pattern = "(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)(-([0-9A-Za-z.-]+))?(\\+([0-9A-Za-z.-]+))?";
in
{
  std.SemanticVersion =
    std.doc ''
      SemVer 2.0.0 version type (`{ major; minor; patch; prerelease; build; }`) with strict parsing, formatting, and precedence comparison (ignoring `+build`).
    ''
    <| (
      std.Type.Data "std.SemanticVersion" {
        major = std.Int;
        minor = std.Int;
        patch = std.Int;
        prerelease = std.List std.String;
        build = std.List std.String;
      }
      // {
        parse = std.doc "Parses a strict SemVer 2.0.0 string into `Option<SemanticVersion>`." (
          s:
          (s |> std.Type.memberOf std.String)
          |> std.Bool.thenSome s
          |> std.Option.flatMap (std.String.match pattern)
          |> std.Option.flatMap (
            m:
            let
              prerelease =
                builtins.elemAt m 4
                |> std.Option.fromNullable
                |> std.Option.mapOr std.List.empty (std.String.split ".");
              build =
                builtins.elemAt m 6
                |> std.Option.fromNullable
                |> std.Option.mapOr std.List.empty (std.String.split ".");
            in
            ((prerelease |> std.List.all isValidPreId) && (build |> std.List.all isValidBuildId))
            |> std.Bool.thenSome (
              std.SemanticVersion {
                major = builtins.fromJSON (builtins.elemAt m 0);
                minor = builtins.fromJSON (builtins.elemAt m 1);
                patch = builtins.fromJSON (builtins.elemAt m 2);
                inherit prerelease build;
              }
            )
          )
        );

        parse' =
          s:
          s
          |> std.SemanticVersion.parse
          |> std.Option.expect' "SemanticVersion.parse': invalid semver '${toString s}'";

        toString = std.doc "Formats a `SemanticVersion` back to canonical SemVer 2.0.0 string form." (
          v:
          let
            r = v |> std.Type.unwrap' std.SemanticVersion;
          in
          "${toString r.major}.${toString r.minor}.${toString r.patch}"
          + (
            (!std.List.isEmpty r.prerelease) |> std.Bool.thenString "-${r.prerelease |> std.String.join "."}"
          )
          + ((!std.List.isEmpty r.build) |> std.Bool.thenString "+${r.build |> std.String.join "."}")
        );

        isPrerelease =
          v: (v |> std.Type.unwrap' std.SemanticVersion).prerelease |> std.List.isEmpty |> std.Bool.not;

        compare =
          std.doc
            "SemVer 2.0.0 precedence comparison (`a |> compare b` returns `-1`, `0`, or `1`, ignoring `+build`)."
            (
              other: v:
              let
                a = v |> std.Type.unwrap' std.SemanticVersion;
                b = other |> std.Type.unwrap' std.SemanticVersion;
              in
              [
                (cmpVal a.major b.major)
                (cmpVal a.minor b.minor)
                (cmpVal a.patch b.patch)
                (cmpPrerelease a.prerelease b.prerelease)
              ]
              |> std.List.find (std.cmp.ne 0)
              |> std.Option.unwrapOr 0
            );

        eq = other: v: (v |> std.SemanticVersion.compare other) == 0;
        ne = other: v: (v |> std.SemanticVersion.compare other) != 0;
        lt = other: v: (v |> std.SemanticVersion.compare other) < 0;
        lte = other: v: (v |> std.SemanticVersion.compare other) <= 0;
        gt = other: v: (v |> std.SemanticVersion.compare other) > 0;
        gte = other: v: (v |> std.SemanticVersion.compare other) >= 0;

        sort = std.List.sortBy (a: b: a |> std.SemanticVersion.lt b);
      }
    );
}
