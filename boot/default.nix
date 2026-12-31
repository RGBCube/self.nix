# Minimal Self 3.0 bootstrapper: ties Stage-0 `{ std, org }` modules (`prelude`, `kernel`, `discover`)
# into a single fixpoint and evaluates all discovered `self`-delimited modules across `directory`.
directory:
let
  merge =
    left: right:
    left
    // builtins.mapAttrs (
      name: value:
      if (left ? ${name}) && builtins.isAttrs left.${name} && builtins.isAttrs value then
        merge left.${name} value
      else
        value
    ) right;

  stage0 =
    let
      prelude = import ./prelude.nix { inherit (stage0) std org; };
      kernel = import ./kernel.nix { inherit (stage0) std org; };
      discover = import ./discover.nix { inherit (stage0) std; };
    in
    merge (merge prelude kernel) discover;
in
stage0.std.kernel.evaluate (
  stage0.std.kernel.discover directory |> stage0.std.kernel.expression.merge { stage0- = stage0; }
)
