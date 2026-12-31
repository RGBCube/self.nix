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
        std.Option.None |> (self.preMap org.nixos.nix.Null.fromOption).encode |> std.test.eq "null";
      encodesSelfObject =
        std.evaluate {
          base- = {
            inherited = 1;
          };
          __hidden = 99;
          nested = {
            ok = true;
          };
        }
        |> self.encode
        |> self.decode'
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
        raw
        |> self.encode
        |> self.decode'
        |> std.test.eq raw;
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
      value
      |> std.Value.check' self
      |> std.Function.fix (
        toPlain: value:
        std.Option.anyOf [
          (value |> std.Value.lte std.Attrs |> std.Bool.thenSome (value |> std.Attrs.map toPlain))
          (value |> std.Value.lte std.List |> std.Bool.thenSome (value |> std.List.map toPlain))
        ]
        |> std.Option.unwrapOr value
      )
      |> std.__builtins.toJSON
    );

    decode' = std.document "Parses a JSON string into a Nix value (throws on invalid JSON)." std.__builtins.fromJSON;
  }
)
