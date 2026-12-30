# Minimal Self 3.0 bootstrapper: wires Stage-0 `{ std, org }` modules (`prelude`, `kernel`, `std`, `discover`)
# and discovers all `self`-delimited modules (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`)
# across `dir` into a single local Self lobby.
dir:
let
  prelude = import ./prelude.nix;

  bind =
    scope: fn:
    builtins.functionArgs fn
    |> prelude.std.Attrs.keys
    |> prelude.std.List.filter (name: scope |> prelude.std.Attrs.containsKey name)
    |> prelude.std.Attrs.fromKeys (name: scope.${name})
    |> fn;

  stage0 = prelude.std.Function.fix (
    boot:
    prelude
    // {
      std = prelude.std // {
        kernel = bind boot (import ./kernel.nix);
      };
    }
  );

  std = bind stage0 (import ./std.nix);
in
std.evaluate (
  bind stage0 (import ./discover.nix) dir |> std.kernel.expr.merge { boot- = { inherit std; }; }
)
