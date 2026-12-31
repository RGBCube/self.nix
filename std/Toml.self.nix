{ std }:
std.document ''
  TOML document contract (top-level table of `Toml.Value`s, no `null`) and `Decoder` (`decode'`).
''
<| std.define (
  self:
  std.test {
    decoder- = std.test.of' std.Decoder;
    target = self;
    values = [ ];

    cases = {
      fitsJson = self |> std.test.fits std.Json;
      jsonNotFitsToml = std.Json |> std.test.notFits self;
      valueFitsJson = self.Value |> std.test.fits std.Json;
      rejectsNull = { a = null; } |> std.test.notFits self;
      decode =
        "[pkg]\nname = \"self\"\n"
        |> self.decode'
        |> std.test.eq {
          pkg.name = "self";
        };
      decoderMapOutput =
        "[pkg]\nname = \"self\"\n"
        |> ((self.mapOutput (doc: doc.pkg)).mapOutput (pkg: pkg.name)).decode'
        |> std.test.eq "self";
    };
  }
  <| {
    decoder- = std.Decoder;
    contract- = std.Contract.Named "std.Toml" (std.Attrs self.Value);

    Value =
      std.document ''
        TOML value contract (`Bool | Integer | Float | String | List<Toml.Value> | Attrs<Toml.Value>`, no `null`).
      ''
      <| std.Contract.Named "std.Toml.Value" (
        std.Contract.Variant {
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
