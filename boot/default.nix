# Minimal Self 3.0 bootstrapper: injects core primitives at `std` and discovers
# all `self`-delimited modules (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`)
# across `rootDir` into a single local Self lobby.
rootDir:
let
  prelude = import ./prelude.nix;
  boot = import ./primitives.nix prelude;
  discovered = boot.discoverDirectory rootDir |> prelude.Option.unwrapOr boot.raw.merge.empty;
in
boot.raw.evaluate { std = boot.primitives; } |> boot.raw.fork discovered
