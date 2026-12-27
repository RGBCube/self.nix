{ std, ... }:
let
  stripMirrors =
    value:
    if std.kernel.isEvaluated value then
      std.kernel.keysOf value |> std.Attrs.fromKeys (k: stripMirrors value.${k})
    else if value |> std.Type.memberOf std.Attrs then
      value |> std.Attrs.map (_: stripMirrors)
    else if value |> std.Type.memberOf std.List then
      value |> std.List.map stripMirrors
    else
      value;
in
{
  std.Json =
    std.doc ''
      JSON value type (`null | Bool | Int | Float | String | List<Json> | Attrs<Json>`) and `encode` / `decode'`.
    ''
    <| (
      std.Type.Variant {
        Null = null;
        Bool = std.Bool;
        Int = std.Int;
        Float = std.Float;
        String = std.String;
        Array = std.List std.Json;
        Object = std.Attrs std.Json;
      }
      // {
        __description__ = "std.Json";
        encode =
          std.doc "Validates `value` against `std.Json`, strips Self mirrors, and encodes to a JSON string."
            (
              value:
              value
              |> std.Type.check' std.Json
              |> stripMirrors
              |> builtins.toJSON
            );
        decode' = std.doc "Parses a JSON string into a Nix value (throws on invalid JSON)." builtins.fromJSON;
      }
    );
}
