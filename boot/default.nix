# Minimal Self 3.0 bootstrapper: injects Stage-0 primitives at `std` via parent delegation
# and discovers all `self`-delimited modules (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`)
# across `dir` into a single local Self lobby.
dir:
let
  prelude = import ./prelude.nix;
  kernel = import ./kernel.nix prelude;
  std = import ./std.nix prelude kernel;
  discover = import ./discover.nix prelude kernel;
in
std.evaluate (kernel.merge { boot- = { inherit std; }; } (discover dir))
