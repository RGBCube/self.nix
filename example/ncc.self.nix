# Self-hosted mini-`ncc` demo (domain prototypes, partial overrides, CoW `MOUNT` via parent delegation,
# and purely local `buildsOf`/`runsOf` `std.Annotation.aggregate`ors — zero global root leakage!).
{ std }:
let
  buildsOf =
    workspace:
    workspace
    |> workspace.org.nixos.build.aggregate (
      keyPath: items: {
        kind = "build-farm";
        key = keyPath |> std.String.join ".";
        inherit items;
      }
    );

  runsOf =
    workspace:
    workspace
    |> workspace.org.nixos.run.aggregate (
      keyPath: items: {
        kind = "run-sequence";
        key = keyPath |> std.String.join ".";
        inherit items;
      }
    );

  # Local mini-`ncc` workspace evaluated with `std.object` + parent delegation overlay.
  baseWorkspace = std.object (
    std.define (workspace: {
      org.nixos = {
        build.annotation- = std.Annotation;
        run.annotation- = std.Annotation;
      };

      org.age-encryption.secret =
        std.document ''
          Reusable prototype for age-encrypted secrets.
        ''
        <| std.define (self: {
          name = "secret";
          enable = !std.String.isEmpty self.ciphertext;
          rawRecipients = [ "ssh-ed25519 ADMIN" ];
          recipients =
            std.document "SSH public keys allowed to decrypt this secret."
            <| std.final (
              self.rawRecipients |> std.List.deduplicate |> std.Contract.check' (std.List std.String)
            );
          ciphertext = "";

          edit = "rage --decrypt [${self.ciphertext |> std.Contract.check' std.String}] --recipients ${
            self.recipients |> std.String.join ","
          }";

          verify =
            workspace.org.nixos.build { org.age-encryption.verify = true; }
            <| std.merge.when self.enable "verify-secret(${self.name})";
          rekey =
            workspace.org.nixos.run { org.age-encryption.rekey = true; }
            <| std.merge.when self.enable "rekey-secret(${self.name})";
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

      org.kotlinlang.ktfmt = std.define (self: {
        release = {
          version = "0.54";
          hash = "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN";
        };
        package = "ktfmt-${self.release.version} (${self.release.hash})";
        fmt = workspace.org.nixos.build { std.fmt = true; } <| "fmt-ktfmt-${self.release.version}";
        update.release =
          workspace.org.nixos.run { std.update.source.release = true; }
          <| "update-ktfmt-from-${self.release.version}";
      });

      org.rust-lang = {
        cargo.update =
          workspace.org.nixos.run {
            std.update.source.cargo = true;
            org.rust-lang.cargo.update = true;
          }
          <| "update-cargo-lock";
        fmt = workspace.org.nixos.build { std.fmt = true; } <| "fmt-rust";
      };

      com.deno.fmt = workspace.org.nixos.build { std.fmt = true; } <| "fmt-deno";
      org.nixos.nix.fmt = workspace.org.nixos.build { std.fmt = true; } <| "fmt-nix";
      org.nixos.nixpkgs = {
        source = {
          ref = "github:NixOS/nixpkgs/nixos-unstable";
          rev = "08188e722768";
        };
        update.flake = workspace.org.nixos.run { std.update.source.flake = true; } <| "update-nixpkgs";
      };

      # Self-hosted CoW `MOUNT` using an isolated `std.object` root (zero host-lobby leakage!)
      computer.helium =
        let
          ctx = std.object (
            std.define (mounted: {
              org.nixos.nixpkgs = workspace.org.nixos.nixpkgs;
              # Repo-local pin that stays scoped to Helium's eval and never leaks into host:
              org.helium-internal.secretFlag = true;
              computer.helium = std.define (self: {
                package = "helium-browser-1.0 (nixpkgs=${mounted.org.nixos.nixpkgs.source.rev})";
                version = "1.0";
                check = workspace.org.nixos.build { std.check = true; } <| "check-helium-${self.version}";
                update.flake =
                  workspace.org.nixos.run { std.update.source.flake = true; }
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

  workspace = std.object {
    base- = baseWorkspace;
    org.kotlinlang.ktfmt.release.version = "0.55";
  };

  builds = workspace |> buildsOf;
  runs = workspace |> runsOf;
in
std.test {
  recipientsDeduped =
    workspace.be.rgbcu.secret.wifi.recipients
    |> std.test.eq [
      "ssh-ed25519 ADMIN"
      "ssh-ed25519 PALA"
    ];
  docInherited =
    (std.metadata.of' workspace.be.rgbcu.secret.wifi).std.object.slots.recipients.metadata.std.document
    |> std.test.eq "SSH public keys allowed to decrypt this secret.";
  ownDocAbsent = std.document.of workspace.be.rgbcu.secret.wifi |> std.test.eq std.Option.None;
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
