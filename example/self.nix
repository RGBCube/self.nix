# Pure Self delegation, Variants, and CUE-style value validation showcase (`example.*`, RFC 2606).
{ std }:
std.define (
  example:
  std.test {
    alice = example.alice.greeting |> std.test.eq "HELLO, ALICE!";
    bob = example.bob.greeting |> std.test.eq ">>> HELLO, BOB! <<<";
    charlie = example.charlie.greeting |> std.test.eq "hello, charlie / bonjour, charlie";
    ambiguousThrows = example.ambiguous.greeting |> std.test.throws;
    colorVariant =
      example.Color.Rgb {
        r = 1;
        g = 2;
        b = 3;
      }
      |> std.test.fits example.Color;
    serviceEndpoint = example.service.endpoint.host |> std.test.eq "localhost";
  }
  <| {
    traits.greeter = std.define (self: {
      name = "world";
      greeting = "hello, ${self.name}";
    });

    traits.french = std.define (self: {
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

    charlie = std.define (self: {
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

    http.Error = std.define (self: {
      contract- = std.Contract.Variant {
        inherit (self) NotFound Server;
      };

      NotFound = std.Contract.Unit "example.http.Error.NotFound";
      Server = std.Contract.Data "example.http.Error.Server" std.String;
    });

    app.Error = std.define (self: {
      contract- = std.Contract.Variant {
        http = example.http.Error;
        inherit (self) Io Cancelled;
      };

      Io = std.Contract.Data "example.app.Error.Io" std.String;
      Cancelled = std.Contract.Unit "example.app.Error.Cancelled";
    });

    Color =
      std.document ''
        RGB or transparent color value.
      ''
      <| std.define (self: {
        contract- = std.Contract.Variant {
          inherit (self) Rgb Transparent;
        };

        Rgb =
          std.document "24-bit RGB color (`{ r; g; b }`)."
          <| std.Contract.Data "example.Color.Rgb" {
            r = std.Integer;
            g = std.Integer;
            b = std.Integer;
          };
        Transparent =
          std.document "Fully transparent color." <| std.Contract.Unit "example.Color.Transparent";
      });

    Scalar = {
      contract- = std.Contract.Variant {
        inherit (std) String Integer Bool;
      };
    };

    service = {
      endpoint =
        {
          host = "localhost";
          port = std.Option.Some 8080;
        }
        |> std.Contract.check' {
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
        |> std.Contract.check' example.Color;
    };
  }
)
