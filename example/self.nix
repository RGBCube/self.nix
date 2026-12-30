# Pure Self delegation, Variants, and CUE-style value validation showcase (`example.*`, RFC 2606).
{ std }:
std.object (
  example:
  std.test.suite {
    alice = example.alice.greeting |> std.test.eq "HELLO, ALICE!";
    bob = example.bob.greeting |> std.test.eq ">>> HELLO, BOB! <<<";
    charlie = example.charlie.greeting |> std.test.eq "hello, charlie / bonjour, charlie";
    ambiguousThrows = std.test.throws example.ambiguous.greeting;
    colorVariant =
      (example.Color.Rgb {
        r = 1;
        g = 2;
        b = 3;
      })
      |> std.test.fits example.Color;
    serviceEndpoint = example.service.endpoint.host |> std.test.eq "localhost";
  }
  <| {
    traits.greeter = std.object (self: {
      name = "world";
      greeting = "hello, ${self.name}";
    });

    traits.french = std.object (self: {
      name = "monde";
      greeting = "bonjour, ${self.name}";
    });

    traits.loud = {
      greeter- = example.traits.greeter;
      greeting = std.resend (prev: "${std.String.toUpper prev}!");
    };

    alice = {
      loud- = example.traits.loud;
      name = "alice";
    };

    bob = {
      loud- = example.traits.loud;
      name = "bob";
      greeting = std.resend (prev: ">>> ${prev} <<<");
    };

    charlie = std.object (self: {
      english- = example.traits.greeter;
      french- = example.traits.french;
      name = "charlie";
      greeting = "${self.english-.greeting} / ${self.french-.greeting}";
    });

    ambiguous = {
      english- = example.traits.greeter;
      french- = example.traits.french;
      name = "ambiguous";
    };

    http.Error = std.object (self: {
      variant- = std.Value.Variant {
        inherit (self) NotFound Server;
      };

      NotFound = std.Value.Unit "example.http.Error.NotFound";
      Server = std.Value.Data "example.http.Error.Server" std.String;
    });

    app.Error = std.object (self: {
      variant- = std.Value.Variant {
        http = example.http.Error;
        inherit (self) Io Cancelled;
      };

      Io = std.Value.Data "example.app.Error.Io" std.String;
      Cancelled = std.Value.Unit "example.app.Error.Cancelled";
    });

    Color =
      std.document ''
        RGB or transparent color value.
      ''
      <| std.object (self: {
        variant- = std.Value.Variant {
          inherit (self) Rgb Transparent;
        };

        Rgb =
          std.document "24-bit RGB color (`{ r; g; b }`)."
          <| std.Value.Data "example.Color.Rgb" {
            r = std.Integer;
            g = std.Integer;
            b = std.Integer;
          };
        Transparent = std.document "Fully transparent color." <| std.Value.Unit "example.Color.Transparent";
      });

    Scalar = {
      variant- = std.Value.Variant {
        inherit (std) String Integer Bool;
      };
    };

    service = {
      endpoint =
        {
          host = "localhost";
          port = std.Option.Some 8080;
        }
        |> std.Value.check' {
          host = std.String;
          port = std.Option std.Integer;
        }
        |> std.atom;

      accent =
        example.Color.Rgb {
          r = 255;
          g = 128;
          b = 0;
        }
        |> std.Value.check' example.Color;
    };
  }
)
