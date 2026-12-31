{ std }:
std.document ''
  TOML document value (top-level table of `Toml.Value`s, no `null`) and `Decoder` (`decode'`).
''
<| std.object (
  self:
  std.test.suite {
    decoder- = (std.metadataOf' std.Decoder).std.test.spec;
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
          pkgName = (self.postMap (doc: doc.pkg)).postMap (pkg: pkg.name);
        in
        ("[pkg]\nname = \"self\"\n" |> pkgName.decode') |> std.test.eq "self";
    };
  }
  <| {
    decoder- = std.Decoder;
    value- = std.Value.Named "std.Toml" (std.Attrs self.Value);

    Value =
      std.document ''
        TOML value (`Bool | Integer | Float | String | List<Toml.Value> | Attrs<Toml.Value>`, no `null`).
      ''
      <| std.Value.Named "std.Toml.Value" (
        std.Value.Variant {
          Bool = std.Bool;
          Integer = std.Integer;
          Float = std.Float;
          String = std.String;
          Array = std.List self.Value;
          Table = std.Attrs self.Value;
        }
      );

    decode' = std.document "Parses a TOML document string into a Nix attrset (throws on invalid TOML)." std.__builtins.fromTOML;
  }
)
