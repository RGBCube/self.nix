{ std, org }:
std.document ''
  JSON value type (`null | Bool | Integer | Float | String | List<Json> | Attrs<Json>`) and `Codec` (`encode`, `decode'`, `roundtrip`).
''
<| std.object (
  self:
  std.test.suite {
    codec- = (std.metadataOf' std.Codec).std.test.spec;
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
      encodesSelfObject =
        let
          sample = std.evaluate {
            base- = {
              inherited = 1;
            };
            __hidden = 99;
            nested = {
              ok = true;
            };
          };
        in
        (sample |> self.encode |> self.decode')
        |> std.test.eq {
          inherited = 1;
          nested.ok = true;
        };
      encodesPlainDataWithDunderKeys =
        let
          raw = {
            __mirror = "not-a-mirror";
            __hidden = 1;
            "base-" = 2;
          };
        in
        (raw |> self.encode |> self.decode') |> std.test.eq raw;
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

    encode = std.document "Validates `value` against `std.Json` and encodes it to a JSON string." (
      value:
      let
        toPlain =
          value:
          if value |> std.Value.lte std.Attrs then
            value |> std.Attrs.map toPlain
          else if value |> std.Value.lte std.List then
            value |> std.List.map toPlain
          else
            value;
      in
      value
      |> std.Value.check' self
      |> toPlain
      |> std.__builtins.toJSON
    );

    decode' = std.document "Parses a JSON string into a Nix value (throws on invalid JSON)." std.__builtins.fromJSON;
  }
)
