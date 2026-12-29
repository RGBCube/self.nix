# Mini-`ncc` lobby bootstrapped 100% through single-argument `default.nix` (`import ./.`)!
# ZERO `nixpkgs`, ZERO `fetchTree`, ZERO outside kernel references, ZERO root litter!
# Top-level namespaces: `std`, `example`, `org`, `be`, `com`, `computer`.
import ./. (
  { std, ... }:
  std.merge.concat [
    # --- 1. Pure Self demo under `example.*` (RFC 2606): trailing-`-` parents, `resend`
    #        (undirected resend), and `self.<parent>-.<slot>` (directed resend) ---
    {
      example = std.object (
        { self, std, ... }:
        std.test.suite {
          alice = self.alice.greeting |> std.test.eq "HELLO, ALICE!";
          bob = self.bob.greeting |> std.test.eq ">>> HELLO, BOB! <<<";
          charlie = self.charlie.greeting |> std.test.eq "hello, charlie / bonjour, charlie";
          ambiguousThrows = std.test.throws self.ambiguous.greeting;
          colorVariant =
            (self.Color.Rgb {
              r = 1;
              g = 2;
              b = 3;
            })
            |> std.test.fits self.Color;
          serviceEndpoint = self.service.endpoint.host |> std.test.eq "localhost";
        }
        <| {
          traits.greeter = std.object (
            { self, std, ... }:
            {
              name = std.order.early "world";
              greeting = "hello, ${self.name}";
            }
          );

          traits.french = std.object (
            { self, std, ... }:
            {
              name = std.order.early "monde";
              greeting = "bonjour, ${self.name}";
            }
          );

          traits.loud = std.object (
            { std, ... }:
            {
              greeting = std.resend (prev: "${std.String.toUpper prev}!");
            }
          );

          alice = std.object (
            { example, ... }:
            {
              a-loud- = example.traits.loud;
              z-greeter-- = example.traits.greeter;
              name = "alice";
            }
          );

          bob = std.object (
            { example, ... }:
            {
              greeter-- = example.traits.greeter;
              loud- = example.traits.loud;
              name = "bob";
              greeting = std.resend (prev: ">>> ${prev} <<<");
            }
          );

          charlie = std.object (
            { self, example, ... }:
            {
              english- = example.traits.greeter;
              french- = example.traits.french;
              name = "charlie";
              greeting = "${self.english-.greeting} / ${self.french-.greeting}";
            }
          );

          ambiguous = std.object (
            { example, ... }:
            {
              english- = example.traits.greeter;
              french- = example.traits.french;
              name = "ambiguous";
            }
          );
        }
      );
    }

    # --- 2. Unified value/type subtyping showcase: nested `variant-`, unit values, typed `data` ---
    {
      example.http.Error = std.object (
        { self, std, ... }:
        {
          variant- = std.Value.Variant {
            inherit (self) NotFound Server;
          };

          NotFound = std.Value.Unit "example.http.Error.NotFound";
          Server = std.Value.Data "example.http.Error.Server" std.String;
        }
      );

      example.app.Error = std.object (
        {
          self,
          example,
          std,
          ...
        }:
        {
          variant- = std.Value.Variant {
            http = example.http.Error;
            inherit (self) Io Cancelled;
          };

          Io = std.Value.Data "example.app.Error.Io" std.String;
          Cancelled = std.Value.Unit "example.app.Error.Cancelled";
        }
      );

      # Nominal tagged struct: `Rgb` carries its schema directly on its own `Value.Data`!
      example.Color =
        std.doc ''
          RGB or transparent color value.
        ''
        <| std.object (
          { self, std, ... }:
          {
            variant- = std.Value.Variant {
              inherit (self) Rgb Transparent;
            };

            Rgb =
              std.doc "24-bit RGB color (`{ r; g; b }`)."
              <| std.Value.Data "example.Color.Rgb" {
                r = std.Int;
                g = std.Int;
                b = std.Int;
              };
            Transparent = std.doc "Fully transparent color." <| std.Value.Unit "example.Color.Transparent";
          }
        );

      # Union over primitive values (same `Value.Variant` — zero special cases!):
      example.Scalar = std.object (
        { std, ... }:
        {
          variant- = std.Value.Variant {
            inherit (std) String Int Bool;
          };
        }
      );

      # Direct CUE-style value constraints on slots!
      example.service = std.object (
        { example, std, ... }:
        {
          endpoint =
            (std.Value.Struct {
              host = std.String;
              port = std.Option std.Int;
            })
            |> std.merge (
              std.order.early (
                std.boundary {
                  host = "localhost";
                  port = std.Option.Some 8080;
                }
              )
            );

          accent =
            example.Color
            |> std.merge (
              std.order.early (
                example.Color.Rgb {
                  r = 255;
                  g = 128;
                  b = 0;
                }
              )
            );
        }
      );
    }

    # --- 3. Domain trait (`org.age-encryption.secret`) — NOT dumped onto every node! ---
    {
      org.age-encryption.secret =
        std.doc ''
          Reusable trait for age-encrypted secrets.
        ''
        <| std.object (
          { self, std, ... }:
          {
            enable = std.order.early (!std.String.isEmpty self.ciphertext);

            recipients =
              std.doc "SSH public keys allowed to decrypt this secret."
              <| std.merge.concat [
                (std.List std.String)
                (std.order.early [ "ssh-ed25519 ADMIN" ])
                (std.resend std.List.unique |> std.order.finalize)
              ];

            ciphertext = std.String |> std.merge (std.order.early "");

            edit = "rage --decrypt [${self.ciphertext}] --recipients ${self.recipients |> std.String.join ","}";

            builds.org.age-encryption.verify = std.when self.enable "verify-secret(${std.pathOf self})";
            runs.org.age-encryption.rekey = std.when self.enable "rekey-secret(${std.pathOf self})";
          }
        );

      be.rgbcu.secret.wifi = std.object (
        {
          self,
          org,
          std,
          ...
        }:
        std.test.suite {
          recipientsDeduped =
            self.recipients
            |> std.test.eq [
              "ssh-ed25519 ADMIN"
              "ssh-ed25519 PALA"
            ];
          docInherited =
            ((std.reflect self).slots.meta.recipients.org.markdown.documentation)
            |> std.test.eq "SSH public keys allowed to decrypt this secret.";
          ownDocAbsent = (std.docOf self) |> std.test.eq std.Option.None;
        }
        <| {
          secret- = org.age-encryption.secret;
          recipients = std.resend (
            prev:
            prev
            ++ [
              "ssh-ed25519 PALA"
              "ssh-ed25519 ADMIN"
            ]
          );
          ciphertext = "AGE-WIFI-CIPHERTEXT";
        }
      );

      be.rgbcu.secret.disabled = std.object (
        { org, ... }:
        {
          secret- = org.age-encryption.secret;
          enable = false;
          ciphertext = "AGE-UNUSED";
        }
      );
    }

    # --- 4. Records and labels are the same (`org.kotlinlang.ktfmt`) ---
    {
      org.kotlinlang.ktfmt = std.object (
        { self, std, ... }:
        std.test.suite {
          versionOverridden = self.release.version |> std.test.eq "0.55";
          hashPreserved = self.release.hash |> std.test.eq "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
        }
        <| {
          release = {
            version = "0.54" |> std.order.label "ktfmt";
            hash = "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
          };

          package = "ktfmt-${self.release.version} (${self.release.hash})";
          builds.std.fmt = "fmt-ktfmt-${self.release.version}";
          runs.std.update.source.release = "update-ktfmt-from-${self.release.version}";
        }
      );
    }

    # Override explicitly ordered `after` the base label:
    {
      org.kotlinlang.ktfmt.release.version = "0.55" |> std.order.after "ktfmt";
    }

    # --- 5. Dual-axis `builds`/`runs` + aliases ---
    {
      org.rust-lang = std.object (
        { self, ... }:
        {
          cargo.update = "update-cargo-lock";
          builds.std.fmt = "fmt-rust";
          runs.std.update.source.cargo = self.cargo.update;
          runs.org.rust-lang.cargo.update = self.cargo.update;
        }
      );

      com.deno.builds.std.fmt = "fmt-deno";
      org.nixos.nix.builds.std.fmt = "fmt-nix";
      org.nixos.nixpkgs.source = {
        ref = "github:NixOS/nixpkgs/nixos-unstable";
        rev = "08188e722768";
      };
      org.nixos.nixpkgs.runs.std.update.source.flake = "update-nixpkgs";
    }

    # --- 6. Self-hosted `MOUNT`: CoW-forked lobby via `std.fork` ---
    {
      computer.helium = std.object (
        { self, std, ... }:
        let
          ctx =
            std.lobby
            |> std.fork (
              {
                computer.helium = std.object (
                  { self, org, ... }:
                  {
                    package = "helium-browser-1.0 (nixpkgs=${org.nixos.nixpkgs.source.rev})";
                    version = "1.0";
                    builds.std.check = "check-helium-${self.version}";
                    # Helium's own internal updater (must NOT run when mounted into ncc!)
                    runs.std.update.source.flake = "WRONG: mutate /nix/store/fake-helium";
                  }
                );
                # Repo-local pin that stays scoped to Helium's fork and never leaks into ncc:
                org.helium-internal.secretFlag = true;
              }
              |> std.merge { computer.helium.mount- = std.Option.None; }
            );
        in
        std.test.suite {
          readsHostNixpkgs = self.package |> std.test.eq "helium-browser-1.0 (nixpkgs=08188e722768)";
          overridesUpdater = self.runs.std.update.source.flake |> std.test.eq "update-ncc-helium-pin";
          internalScoped = !(std.lobby.org |> std.Attrs.containsKey "helium-internal") |> std.test.ok;
          buildsCollected = (std.BUILDS.std.check { }).items |> std.test.eq [ "check-helium-1.0" ];
        }
        <| {
          mount- = std.boundary ctx.computer.helium;

          source = {
            ref = "github:hate-software/helium";
            rev = "deadbeef";
          };
          runs.std.update.source.flake = "update-ncc-helium-pin";
        }
      );
    }

    # --- 7. Dual-axis `BUILDS` & `RUNS` aggregators living under `std` ---
    {
      std = std.object (
        { self, ... }:
        {
          buildsOf = self.aggregate {
            slot = "builds";
            combine = keyPath: items: {
              kind = "build-farm";
              key = keyPath |> self.String.join ".";
              inherit items;
            };
          };

          runsOf = self.aggregate {
            slot = "runs";
            combine = keyPath: items: {
              kind = "run-sequence";
              key = keyPath |> self.String.join ".";
              inherit items;
            };
          };

          BUILDS = self.boundary (self.buildsOf self.lobby);
          RUNS = self.boundary (self.runsOf self.lobby);
        }
      );
    }
  ]
)
