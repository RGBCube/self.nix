{ std, ... }:
{
  std.Toml =
    std.doc ''
      TOML document type (top-level table of `Toml.Value`s, no `null`) and `decode'` / `decode`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        subtypesJson = self |> std.test.subtypes std.Json;
        jsonNotSubtypesToml = std.Json |> std.test.notSubtypes self;
        valueSubtypesJson = self.Value |> std.test.subtypes std.Json;
        rejectsNull = { a = null; } |> std.test.notSubtypes self;
        decode =
          ("[pkg]\nname = \"self\"\n" |> self.decode')
          |> std.test.eq {
            pkg.name = "self";
          };
      }
      <| {
        type- = std.Type.named "std.Toml" (std.Attrs self.Value);

        Value =
          std.doc ''
            TOML value type (`Bool | Int | Float | String | List<Toml.Value> | Attrs<Toml.Value>`, no `null`).
          ''
          <| std.Type.named "std.Toml.Value" (
            std.Type.Variant {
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
