{ std, ... }:
{
  std.Json =
    std.doc ''
      JSON value type (`null | Bool | Int | Float | String | List<Json> | Attrs<Json>`) and `Codec` (`encode`, `decode`, `decode'`, `roundtrip`).
    ''
    <| std.object (
      {
        self,
        std,
        org,
        ...
      }:
      let
        stripMirrors =
          value:
          if std.kernel.isEvaluated value then
            std.kernel.keysOf value |> std.Attrs.fromKeys (k: stripMirrors value.${k})
          else if value |> std.Value.lte std.Attrs then
            value |> std.Attrs.map (_: stripMirrors)
          else if value |> std.Value.lte std.List then
            value |> std.List.map stripMirrors
          else
            value;
      in
      std.test.suite {
        laws = std.test.laws std.Codec self {
          values = [
            null
            true
            42
            "hi"
            [
              1
              "a"
            ]
            {
              a = 1;
              b = [
                true
                null
                "hi"
              ];
            }
          ];
        };
        rejectsFunction = std.test.throws ((x: x) |> self.encode);
        rejectsPath = std.test.throws (./json.nix |> self.encode);
      }
      <| {
        codec- = std.Codec;
        value- = std.Value.Named "std.Json" (
          std.Value.Variant {
            Null = org.nixos.nix.Null;
            Bool = std.Bool;
            Int = std.Int;
            Float = std.Float;
            String = std.String;
            Array = std.List self;
            Object = std.Attrs self;
          }
        );

        encode =
          std.doc "Validates `value` against `std.Json`, strips Self mirrors, and encodes to a JSON string."
            (
              value:
              value
              |> std.Value.check' self
              |> stripMirrors
              |> builtins.toJSON
            );

        decode' = std.doc "Parses a JSON string into a Nix value (throws on invalid JSON)." builtins.fromJSON;
      }
    );
}
