{ std, ... }:
{
  std.SemanticVersion =
    std.doc ''
      SemVer 2.0.0 version type (`{ major; minor; patch; prerelease; build; }`, `Ord`) with strict parsing, formatting, and precedence comparison (ignoring `+build`).
    ''
    <| std.object (
      { self, std, ... }:
      let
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
            builtins.fromJSON a |> std.Int.compare (builtins.fromJSON b)
          else if aNum then
            std.Ordering.Less
          else if bNum then
            std.Ordering.Greater
          else
            a |> std.String.compare b;

        cmpPrerelease =
          a: b:
          if std.List.isEmpty a && std.List.isEmpty b then
            std.Ordering.Equal
          else if std.List.isEmpty a then
            std.Ordering.Greater
          else if std.List.isEmpty b then
            std.Ordering.Less
          else
            std.Ordering.concat (
              (a |> std.List.zipWith cmpIdent b) ++ [ (std.List.length a |> std.Int.compare (std.List.length b)) ]
            );

        pattern = "(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)(-([0-9A-Za-z.-]+))?(\\+([0-9A-Za-z.-]+))?";
      in
      std.test.suite {
        laws = std.Ord.laws self [
          (self.parse' "1.0.0-alpha")
          (self.parse' "1.0.0-alpha.1")
          (self.parse' "1.0.0-alpha.beta")
          (self.parse' "1.0.0-beta")
          (self.parse' "1.0.0-beta.2")
          (self.parse' "1.0.0-beta.11")
          (self.parse' "1.0.0-rc.1")
          (self.parse' "1.0.0")
        ];
        buildIgnored =
          (self.parse' "1.0.0+build.1" |> self.eq (self.parse' "1.0.0+build.2")) |> std.test.ok;
        roundtrip = (self.parse' "2.3.4-rc.1+sha.abc" |> self.toString) |> std.test.eq "2.3.4-rc.1+sha.abc";
        rejectsLeadingZero = (self.parse "01.2.3") |> std.test.eq std.Option.None;
        isPrerelease =
          ((self.parse' "1.0.0-alpha" |> self.isPrerelease) && !(self.parse' "1.0.0" |> self.isPrerelease))
          |> std.test.ok;
      }
      <| {
        ord- = std.Ord.Trait;
        type- = std.Type.Data "std.SemanticVersion" {
          major = std.Int;
          minor = std.Int;
          patch = std.Int;
          prerelease = std.List std.String;
          build = std.List std.String;
        };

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
            |> std.Bool.thenSome (self {
              major = builtins.fromJSON (builtins.elemAt m 0);
              minor = builtins.fromJSON (builtins.elemAt m 1);
              patch = builtins.fromJSON (builtins.elemAt m 2);
              inherit prerelease build;
            })
          )
        );

        parse' =
          s: s |> self.parse |> std.Option.expect' "SemanticVersion.parse': invalid semver '${toString s}'";

        toString = std.doc "Formats a `SemanticVersion` back to canonical SemVer 2.0.0 string form." (
          v:
          let
            r = v |> std.Type.unwrap' self;
          in
          "${toString r.major}.${toString r.minor}.${toString r.patch}"
          + (
            (!std.List.isEmpty r.prerelease) |> std.Bool.thenString "-${r.prerelease |> std.String.join "."}"
          )
          + ((!std.List.isEmpty r.build) |> std.Bool.thenString "+${r.build |> std.String.join "."}")
        );

        isPrerelease = v: (v |> std.Type.unwrap' self).prerelease |> std.List.isEmpty |> std.Bool.not;

        compare =
          std.doc "SemVer 2.0.0 precedence comparison (`a |> compare b -> std.Ordering`, ignoring `+build`)."
            (
              other: v:
              let
                a = v |> std.Type.unwrap' self;
                b = other |> std.Type.unwrap' self;
              in
              std.Ordering.concat [
                (a.major |> std.Int.compare b.major)
                (a.minor |> std.Int.compare b.minor)
                (a.patch |> std.Int.compare b.patch)
                (cmpPrerelease a.prerelease b.prerelease)
              ]
            );
      }
    );
}
