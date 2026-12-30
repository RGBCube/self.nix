{ std, org }:
let
  stripMirrors =
    value:
    if std.isObject value then
      std.keysOf value |> std.Attrs.fromKeys (key: stripMirrors value.${key})
    else if value |> std.Value.lte std.Attrs then
      value |> std.Attrs.map stripMirrors
    else if value |> std.Value.lte std.List then
      value |> std.List.map stripMirrors
    else
      value;
in
std.document ''
  JSON value type (`null | Bool | Integer | Float | String | List<Json> | Attrs<Json>`) and `Codec` (`encode`, `decode'`, `roundtrip`).
''
<| std.object (
  self:
  std.test.suite {
    codec- = (std.metadataOf std.Codec).std.test.spec;
    target = self;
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

    cases = {
      rejectsFunction = std.test.throws ((value: value) |> self.encode);
      rejectsPath = std.test.throws (./Json.self.nix |> self.encode);
      encoderPreMap =
        let
          encodeOption = self.preMap org.nixos.nix.Null.fromOption;
        in
        (std.Option.None |> encodeOption.encode) |> std.test.eq "null";
    };
  }
  <| {
    codec- = std.Codec;
    value- = std.Value.Named "std.Json" (
      std.Value.Variant {
        Null = org.nixos.nix.Null;
        Bool = std.Bool;
        Integer = std.Integer;
        Float = std.Float;
        String = std.String;
        Array = std.List self;
        Object = std.Attrs self;
      }
    );

    encode =
      std.document
        "Validates `value` against `std.Json`, strips Self mirrors, and encodes to a JSON string."
        (
          value:
          value
          |> std.Value.check' self
          |> stripMirrors
          |> builtins.toJSON
        );

    decode' = std.document "Parses a JSON string into a Nix value (throws on invalid JSON)." builtins.fromJSON;
  }
)
