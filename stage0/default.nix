directory:
let
  std.Attrs.combineRecursive =
    overrides: base:
    base
    // (
      overrides
      |> builtins.mapAttrs (
        key: value:
        if base ? ${key} && builtins.isAttrs base.${key} && builtins.isAttrs value then
          base.${key} |> std.Attrs.combineRecursive value
        else
          value
      )
    );

  stage0 =
    builtins.readDir ./.
    |> (attrs: builtins.removeAttrs attrs [ "default.nix" ])
    |> builtins.attrNames
    |> builtins.map (
      name:
      import ./${name}
      |> (
        fn:
        fn
        |> builtins.functionArgs
        |> builtins.mapAttrs (key: _: stage0.${key})
        |> fn
      )
    )
    |> builtins.foldl' std.Attrs.combineRecursive { };
in
stage0.std.kernel.evaluate (
  stage0.std.kernel.discover directory |> stage0.std.kernel.expression.merge { stage0- = stage0; }
)
