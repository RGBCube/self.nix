# Self-hosted mini-`ncc` demo (domain traits, partial overrides, CoW `MOUNT` via parent delegation,
# and purely local `buildsOf`/`runsOf` metadata aggregators — zero global root leakage!).
{ std }:
let
  buildsOf = std.aggregate {
    select = metadata: (metadata ? org.nixos.build) |> std.Bool.thenSome metadata.org.nixos.build;
    combine = keyPath: items: {
      kind = "build-farm";
      key = keyPath |> std.String.join ".";
      inherit items;
    };
  };

  runsOf = std.aggregate {
    select = metadata: (metadata ? org.nixos.run) |> std.Bool.thenSome metadata.org.nixos.run;
    combine = keyPath: items: {
      kind = "run-sequence";
      key = keyPath |> std.String.join ".";
      inherit items;
    };
  };

  # Local mini-`ncc` workspace evaluated with `std.evaluate` + parent delegation overlay.
  baseWorkspace = std.evaluate (
    std.object (workspace: {
      org.age-encryption.secret =
        std.document ''
          Reusable trait for age-encrypted secrets.
        ''
        <| std.object (self: {
          name = "secret";
          enable = !std.String.isEmpty self.ciphertext;
          rawRecipients = [ "ssh-ed25519 ADMIN" ];
          recipients =
            std.document "SSH public keys allowed to decrypt this secret."
            <| (self.rawRecipients |> std.List.unique |> std.Value.check' (std.List std.String));
          ciphertext = "";

          edit =
            let
              ciphertext = self.ciphertext |> std.Value.check' std.String;
            in
            "rage --decrypt [${ciphertext}] --recipients ${self.recipients |> std.String.join ","}";

          verify =
            std.metadata { org.nixos.build.org.age-encryption.verify = true; }
            <| std.when self.enable "verify-secret(${self.name})";
          rekey =
            std.metadata { org.nixos.run.org.age-encryption.rekey = true; }
            <| std.when self.enable "rekey-secret(${self.name})";
        });

      be.rgbcu.secret.wifi = {
        secret- = workspace.org.age-encryption.secret;
        name = "be.rgbcu.secret.wifi";
        rawRecipients = std.resend (
          prev:
          prev
          ++ [
            "ssh-ed25519 PALA"
            "ssh-ed25519 ADMIN"
          ]
        );
        ciphertext = "AGE-WIFI-CIPHERTEXT";
      };

      be.rgbcu.secret.disabled = {
        secret- = workspace.org.age-encryption.secret;
        name = "be.rgbcu.secret.disabled";
        enable = false;
        ciphertext = "AGE-UNUSED";
      };

      org.kotlinlang.ktfmt = std.object (self: {
        release = {
          version = "0.54";
          hash = "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
        };
        package = "ktfmt-${self.release.version} (${self.release.hash})";
        fmt = std.metadata { org.nixos.build.std.fmt = true; } <| "fmt-ktfmt-${self.release.version}";
        update.release =
          std.metadata { org.nixos.run.std.update.source.release = true; }
          <| "update-ktfmt-from-${self.release.version}";
      });

      org.rust-lang = {
        cargo.update =
          std.metadata {
            org.nixos.run.std.update.source.cargo = true;
            org.nixos.run.org.rust-lang.cargo.update = true;
          }
          <| "update-cargo-lock";
        fmt = std.metadata { org.nixos.build.std.fmt = true; } <| "fmt-rust";
      };

      com.deno.fmt = std.metadata { org.nixos.build.std.fmt = true; } <| "fmt-deno";
      org.nixos.nix.fmt = std.metadata { org.nixos.build.std.fmt = true; } <| "fmt-nix";
      org.nixos.nixpkgs = {
        source = {
          ref = "github:NixOS/nixpkgs/nixos-unstable";
          rev = "08188e722768";
        };
        update.flake = std.metadata { org.nixos.run.std.update.source.flake = true; } <| "update-nixpkgs";
      };

      # Self-hosted CoW `MOUNT` using an isolated `std.evaluate` root (zero host-lobby leakage!)
      computer.helium =
        let
          ctx = std.evaluate (
            std.object (mounted: {
              org.nixos.nixpkgs = workspace.org.nixos.nixpkgs;
              # Repo-local pin that stays scoped to Helium's eval and never leaks into host:
              org.helium-internal.secretFlag = true;
              computer.helium = std.object (self: {
                package = "helium-browser-1.0 (nixpkgs=${mounted.org.nixos.nixpkgs.source.rev})";
                version = "1.0";
                check = std.metadata { org.nixos.build.std.check = true; } <| "check-helium-${self.version}";
                update.flake =
                  std.metadata { org.nixos.run.std.update.source.flake = true; }
                  <| "WRONG: mutate /nix/store/fake-helium";
              });
            })
          );
        in
        {
          mount- = std.atom ctx.computer.helium;
          source = {
            ref = "github:hate-software/helium";
            rev = "deadbeef";
          };
          update.flake = "update-ncc-helium-pin";
        };
    })
  );

  workspace = std.evaluate {
    base- = baseWorkspace;
    org.kotlinlang.ktfmt.release.version = "0.55";
  };

  builds = workspace |> buildsOf;
  runs = workspace |> runsOf;
in
std.test.suite {
  recipientsDeduped =
    workspace.be.rgbcu.secret.wifi.recipients
    |> std.test.eq [
      "ssh-ed25519 ADMIN"
      "ssh-ed25519 PALA"
    ];
  docInherited =
    ((std.mirrorOf' workspace.be.rgbcu.secret.wifi).slots.recipients.metadata.org.markdown.documentation)
    |> std.test.eq "SSH public keys allowed to decrypt this secret.";
  ownDocAbsent = (std.documentOf workspace.be.rgbcu.secret.wifi) |> std.test.eq std.Option.None;
  verifyAggregated =
    (builds.org.age-encryption.verify { }).items
    |> std.test.eq [ "verify-secret(be.rgbcu.secret.wifi)" ];
  rekeyAggregated =
    (runs.org.age-encryption.rekey { }).items |> std.test.eq [ "rekey-secret(be.rgbcu.secret.wifi)" ];
  ktfmtVersionOverridden = workspace.org.kotlinlang.ktfmt.release.version |> std.test.eq "0.55";
  ktfmtHashPreserved =
    workspace.org.kotlinlang.ktfmt.release.hash
    |> std.test.eq "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
  heliumReadsHostNixpkgs =
    workspace.computer.helium.package |> std.test.eq "helium-browser-1.0 (nixpkgs=08188e722768)";
  heliumOverridesUpdater =
    workspace.computer.helium.update.flake |> std.test.eq "update-ncc-helium-pin";
  heliumInternalScoped = !(workspace.org |> std.Attrs.containsKey "helium-internal") |> std.test.ok;
  buildsCollected = (builds.std.check { }).items |> std.test.eq [ "check-helium-1.0" ];
  runsCollected =
    (runs.std.update.source.flake { }).items
    |> std.test.eq [
      "update-ncc-helium-pin"
      "update-nixpkgs"
    ];
  fmtCollected =
    (builds.std.fmt { }).items
    |> std.test.eq [
      "fmt-deno"
      "fmt-ktfmt-0.55"
      "fmt-nix"
      "fmt-rust"
    ];
}
<| {
  inherit buildsOf runsOf;
  workspace = std.atom workspace;
}
