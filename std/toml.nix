{ std, ... }:
{
  std.Toml =
    std.doc ''
      TOML document value (top-level table of `Toml.Value`s, no `null`) and `Decoder` (`decode'`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        decoder- = std.test.specOf std.Decoder;
        target = self;
        values = [ ];

        cases = {
          fitsJson = self |> std.test.fits std.Json;
          jsonNotFitsToml = std.Json |> std.test.notFits self;
          valueFitsJson = self.Value |> std.test.fits std.Json;
          rejectsNull = { a = null; } |> std.test.notFits self;
          decode =
            ("[pkg]\nname = \"self\"\n" |> self.decode')
            |> std.test.eq {
              pkg.name = "self";
            };
          decoderPostMap =
            let
              pkgName =
                self
                |> std.Decoder.postMap (doc: doc.pkg)
                |> std.Decoder.postMap (pkg: pkg.name);
            in
            ("[pkg]\nname = \"self\"\n" |> pkgName.decode') |> std.test.eq "self";
        };
      }
      <| {
        decoder- = std.Decoder;
        value- = std.Value.Named "std.Toml" (std.Attrs self.Value);

        Value =
          std.doc ''
            TOML value (`Bool | Int | Float | String | List<Toml.Value> | Attrs<Toml.Value>`, no `null`).
          ''
          <| std.Value.Named "std.Toml.Value" (
            std.Value.Variant {
              Bool = std.Bool;
              Int = std.Int;
              Float = std.Float;
              String = std.String;
              Array = std.List self.Value;
              Table = std.Attrs self.Value;
            }
          );

        decode' = std.doc "Parses a TOML document string into a Nix attrset (throws on invalid TOML)." builtins.fromTOML;
      }
    );
}
