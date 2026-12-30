# Mini-`ncc` lobby bootstrapped 100% through single-argument `default.nix` (`import ./.`)!
# ZERO `nixpkgs`, ZERO `fetchTree`, ZERO outside kernel references, ZERO root litter!
# Top-level namespaces: `std`, `example`, `org`, `be`, `com`, `computer`.
let
  base = import ./. (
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
              { self, ... }:
              {
                name = "world";
                greeting = "hello, ${self.name}";
              }
            );

            traits.french = std.object (
              { self, ... }:
              {
                name = "monde";
                greeting = "bonjour, ${self.name}";
              }
            );

            traits.loud = std.object (
              { example, std, ... }:
              {
                greeter- = example.traits.greeter;
                greeting = std.resend (prev: "${std.String.toUpper prev}!");
              }
            );

            alice = std.object (
              { example, ... }:
              {
                loud- = example.traits.loud;
                name = "alice";
              }
            );

            bob = std.object (
              { example, ... }:
              {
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

        # CUE-style value validation on slots (pure Self `check'`):
        example.service = std.object (
          { example, std, ... }:
          {
            endpoint =
              {
                host = "localhost";
                port = std.Option.Some 8080;
              }
              |> std.Value.check' {
                host = std.String;
                port = std.Option std.Int;
              }
              |> std.atom;

            accent =
              example.Color.Rgb {
                r = 255;
                g = 128;
                b = 0;
              }
              |> std.Value.check' example.Color;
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
              enable = !std.String.isEmpty self.ciphertext;

              rawRecipients = [ "ssh-ed25519 ADMIN" ];

              recipients =
                std.doc "SSH public keys allowed to decrypt this secret."
                <| (self.rawRecipients |> std.List.unique |> std.Value.check' (std.List std.String));

              ciphertext = "";

              edit =
                let
                  ct = self.ciphertext |> std.Value.check' std.String;
                in
                "rage --decrypt [${ct}] --recipients ${self.recipients |> std.String.join ","}";

              verify =
                std.meta { org.nixos.build.org.age-encryption.verify = true; }
                <| std.when self.enable "verify-secret(${std.pathOf self})";
              rekey =
                std.meta { org.nixos.run.org.age-encryption.rekey = true; }
                <| std.when self.enable "rekey-secret(${std.pathOf self})";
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
            verifyAggregated =
              (std.BUILDS.org.age-encryption.verify { }).items
              |> std.test.eq [ "verify-secret(.be.rgbcu.secret.wifi)" ];
            rekeyAggregated =
              (std.RUNS.org.age-encryption.rekey { }).items
              |> std.test.eq [ "rekey-secret(.be.rgbcu.secret.wifi)" ];
          }
          <| {
            secret- = org.age-encryption.secret;
            rawRecipients = std.resend (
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
              version = "0.54";
              hash = "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
            };

            package = "ktfmt-${self.release.version} (${self.release.hash})";
            fmt = std.meta { org.nixos.build.std.fmt = true; } <| "fmt-ktfmt-${self.release.version}";
            update.release =
              std.meta { org.nixos.run.std.update.source.release = true; }
              <| "update-ktfmt-from-${self.release.version}";
          }
        );
      }

      # --- 5. Domain-scoped mirror-annotated builds/runs + aliases ---
      {
        org.rust-lang = std.object (
          { std, ... }:
          {
            cargo.update =
              std.meta {
                org.nixos.run.std.update.source.cargo = true;
                org.nixos.run.org.rust-lang.cargo.update = true;
              }
              <| "update-cargo-lock";
            fmt = std.meta { org.nixos.build.std.fmt = true; } <| "fmt-rust";
          }
        );

        com.deno.fmt = std.meta { org.nixos.build.std.fmt = true; } <| "fmt-deno";
        org.nixos.nix.fmt = std.meta { org.nixos.build.std.fmt = true; } <| "fmt-nix";
        org.nixos.nixpkgs = {
          source = {
            ref = "github:NixOS/nixpkgs/nixos-unstable";
            rev = "08188e722768";
          };
          update.flake = std.meta { org.nixos.run.std.update.source.flake = true; } <| "update-nixpkgs";
        };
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
                    {
                      self,
                      org,
                      std,
                      ...
                    }:
                    {
                      package = "helium-browser-1.0 (nixpkgs=${org.nixos.nixpkgs.source.rev})";
                      version = "1.0";
                      check = std.meta { org.nixos.build.std.check = true; } <| "check-helium-${self.version}";
                      # Helium's own internal updater (must NOT run when mounted into ncc!)
                      update.flake =
                        std.meta { org.nixos.run.std.update.source.flake = true; }
                        <| "WRONG: mutate /nix/store/fake-helium";
                    }
                  );
                  # Repo-local pin that stays scoped to Helium's fork and never leaks into ncc:
                  org.helium-internal.secretFlag = true;
                }
                |> std.merge { computer.helium.mount- = { }; }
              );
          in
          std.test.suite {
            readsHostNixpkgs = self.package |> std.test.eq "helium-browser-1.0 (nixpkgs=08188e722768)";
            overridesUpdater = self.update.flake |> std.test.eq "update-ncc-helium-pin";
            internalScoped = !(std.lobby.org |> std.Attrs.containsKey "helium-internal") |> std.test.ok;
            buildsCollected = (std.BUILDS.std.check { }).items |> std.test.eq [ "check-helium-1.0" ];
            runsCollected =
              (std.RUNS.std.update.source.flake { }).items
              |> std.test.eq [
                "update-ncc-helium-pin"
                "update-nixpkgs"
              ];
            fmtCollected =
              (std.BUILDS.std.fmt { }).items
              |> std.test.eq [
                "fmt-deno"
                "fmt-ktfmt-0.55"
                "fmt-nix"
                "fmt-rust"
              ];
          }
          <| {
            mount- = std.atom ctx.computer.helium;

            source = {
              ref = "github:hate-software/helium";
              rev = "deadbeef";
            };
            update.flake = "update-ncc-helium-pin";
          }
        );
      }

      # --- 7. Composed `Orderable` + `Steppable` (`org.semver.Version`) ---
      {
        org.semver.Version = std.object (
          { self, std, ... }:
          std.test.suite {
            steppable- = std.test.specOf std.Steppable;
            target = self;
            values = [
              {
                major = 0;
                minor = 9;
                patch = 0;
              }
              {
                major = 1;
                minor = 2;
                patch = 1;
              }
              {
                major = 1;
                minor = 2;
                patch = 3;
              }
              {
                major = 1;
                minor = 10;
                patch = 0;
              }
            ];

            cases = {
              format =
                self.format {
                  major = 1;
                  minor = 2;
                  patch = 3;
                }
                |> std.test.eq "1.2.3";
            };
          }
          <| {
            # Make the composed Orderable the parent:
            orderable- =
              std.Int
              |> std.Orderable.by (v: v.major)
              |> std.Orderable.thenBy (std.Int |> std.Orderable.by (v: v.minor))
              |> std.Orderable.thenBy (std.Int |> std.Orderable.by (v: v.patch));

            steppable- = std.Steppable;

            # Step patch versions.
            next = v: std.Option.Some (v // { patch = v.patch + 1; });
            prev = v: (v.patch > 0) |> std.Bool.thenSome (v // { patch = v.patch - 1; });

            format = v: "${toString v.major}.${toString v.minor}.${toString v.patch}";
          }
        );

        example.versions = std.object (
          {
            self,
            org,
            std,
            ...
          }:
          let
            releases = [
              {
                major = 1;
                minor = 10;
                patch = 0;
              }
              {
                major = 1;
                minor = 2;
                patch = 3;
              }
              {
                major = 1;
                minor = 2;
                patch = 1;
              }
              {
                major = 0;
                minor = 9;
                patch = 0;
              }
            ];
          in
          std.test.suite {
            sorted =
              (self.sorted |> std.List.map org.semver.Version.format)
              |> std.test.eq [
                "0.9.0"
                "1.2.1"
                "1.2.3"
                "1.10.0"
              ];
            latest =
              (self.latest |> std.Option.map org.semver.Version.format) |> std.test.eq (std.Option.Some "1.10.0");
            patches =
              (self.patches |> std.List.map org.semver.Version.format)
              |> std.test.eq [
                "1.2.1"
                "1.2.2"
                "1.2.3"
              ];
          }
          <| {
            # 0.9.0, 1.2.1, 1.2.3, 1.10.0
            sorted = releases |> org.semver.Version.sort |> std.atom;

            # Some 1.10.0
            latest = releases |> std.List.maxBy (a: b: a |> org.semver.Version.lt b);

            # [ 1.2.1, 1.2.2, 1.2.3 ]
            patches =
              {
                major = 1;
                minor = 2;
                patch = 1;
              }
              |> org.semver.Version.range {
                major = 1;
                minor = 2;
                patch = 3;
              }
              |> std.atom;
          }
        );
      }

      # --- 8. Mirror-metadata `BUILDS` & `RUNS` aggregators living under `std` ---
      {
        std = std.object (
          { self, ... }:
          {
            buildsOf = self.aggregate {
              select = meta: (meta ? org.nixos.build) |> self.Bool.thenSome meta.org.nixos.build;
              combine = keyPath: items: {
                kind = "build-farm";
                key = keyPath |> self.String.join ".";
                inherit items;
              };
            };

            runsOf = self.aggregate {
              select = meta: (meta ? org.nixos.run) |> self.Bool.thenSome meta.org.nixos.run;
              combine = keyPath: items: {
                kind = "run-sequence";
                key = keyPath |> self.String.join ".";
                inherit items;
              };
            };

            BUILDS = self.lobby |> self.buildsOf |> self.atom;
            RUNS = self.lobby |> self.runsOf |> self.atom;
          }
        );
      }
    ]
  );
in
# Overlay-style partial override via `std.fork` (preserves `release.hash` without global labels):
base
|> base.std.fork {
  org.kotlinlang.ktfmt.release.version = "0.55";
}
