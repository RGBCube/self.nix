{ std, ... }:
{
  std.Toml =
    std.doc ''
      TOML document type (top-level table of `Toml.Value`s, no `null`) and `decode'`.
    ''
    <| (
      std.Attrs std.Toml.Value
      // {
        __description__ = "std.Toml";

        Value =
          std.doc ''
            TOML value type (`Bool | Int | Float | String | List<Toml.Value> | Attrs<Toml.Value>`, no `null`).
          ''
          <| (
            std.Type.Variant {
              Bool = std.Bool;
              Int = std.Int;
              Float = std.Float;
              String = std.String;
              Array = std.List std.Toml.Value;
              Table = std.Attrs std.Toml.Value;
            }
            // {
              __description__ = "std.Toml.Value";
            }
          );

        decode' = std.doc "Parses a TOML document string into a Nix attrset (throws on invalid TOML)." builtins.fromTOML;
      }
    );
}
