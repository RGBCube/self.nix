# Pure Self-in-Nix kernel & standard library — zero `nixpkgs/lib`, zero external imports,
# only Nix `builtins`!
#
# Two-stage architecture:
#   Stage 0 (`boot/`): minimal pure-Nix seed needed to boot the Self 3.0 evaluator.
#   Stage 1 (`std/`):  full Self-hosted standard library (CUE value lattice, algebraic classes,
#                      in-system tests, rich data types, Nix interop) evaluated BY the Self kernel!
#
# Calling `import ./. rootModule` boots the full Self lobby and forks `rootModule` inside it.
rootModule:
let
  mergeRec =
    a: b:
    a
    // builtins.mapAttrs (
      k: v:
      if
        builtins.hasAttr k a
        && builtins.isAttrs a.${k}
        && !(builtins.hasAttr "__tag__" a.${k})
        && builtins.isAttrs v
        && !(builtins.hasAttr "__tag__" v)
      then
        mergeRec a.${k} v
      else
        v
    ) b;

  stripSelf =
    value:
    if !builtins.isAttrs value || builtins.hasAttr "__tag__" value then
      value
    else if builtins.hasAttr "__self__" value then
      if value.__self__ == "atom" || value.__self__ == "meta" then
        stripSelf value.value
      else if value.__self__ == "object" then
        let
          obj = stripSelf (
            value.fn {
              std = bootStd;
              self = obj;
            }
          );
        in
        obj
      else if value.__self__ == "merge" then
        if builtins.isAttrs value.fst && (value.fst.__self__ or "") == "empty" then
          stripSelf value.snd
        else if builtins.isAttrs value.snd && (value.snd.__self__ or "") == "empty" then
          stripSelf value.fst
        else
          mergeRec (stripSelf value.fst) (stripSelf value.snd)
      else
        { }
    else
      builtins.mapAttrs (_: stripSelf) value;

  # Stage 0: minimal pure-Nix Self VM bootstrap seed.
  bootModules = builtins.map (file: import file { std = bootStd; }) [
    ./boot/function.nix
    ./boot/cmp.nix
    ./boot/bool.nix
    ./boot/option.nix
    ./boot/list.nix
    ./boot/attrs.nix
    ./boot/string.nix
    ./boot/nix.nix
    ./boot/kernel.nix
    ./boot/self.nix
  ];

  bootStd = (builtins.foldl' (acc: m: mergeRec acc (stripSelf m)) { } bootModules).std;

  bootBaseStd = bootStd.kernel.runtime.evalObject {
    baseStd = bootBaseStd;
    path = [ "std" ];
    defs =
      bootModules
      |> bootStd.List.filterMap (bootStd.Attrs.get "std")
      |> bootStd.merge.concat
      |> bootStd.kernel.def.flatten { };
  };

  # Stage 1: full Self-hosted standard library evaluated BY the Self kernel.
  stdLobby =
    bootStd.kernel.runtime.evalObject {
      baseStd = bootBaseStd;
      defs = bootModules |> bootStd.merge.concat |> bootStd.kernel.def.flatten { };
    }
    |> bootStd.fork (
      (
        (
          builtins.map import [
            ./std/value.nix
            ./std/test.nix
            ./std/class/equatable.nix
            ./std/class/orderable.nix
            ./std/class/bounded.nix
            ./std/class/steppable.nix
            ./std/class/numeric.nix
            ./std/class/combinable.nix
            ./std/class/reducible.nix
            ./std/class/lattice.nix
            ./std/class/producer.nix
            ./std/class/consumer.nix
            ./std/class/biproducer.nix
            ./std/class/adapter.nix
            ./std/class/filterable.nix
            ./std/class/fallback.nix
            ./std/class/applicable.nix
            ./std/class/fallback-empty.nix
            ./std/class/chainable.nix
            ./std/class/foldable.nix
            ./std/class/traversable.nix
            ./std/class/encoder.nix
            ./std/class/decoder.nix
            ./std/class/codec.nix
            ./std/predicate.nix
            ./std/optics.nix
            ./std/validation.nix
            ./std/self.nix
            ./std/function.nix
            ./std/cmp.nix
            ./std/bool.nix
            ./std/int.nix
            ./std/float.nix
            ./std/list.nix
            ./std/attrs.nix
            ./std/string.nix
            ./std/option.nix
            ./std/result.nix
            ./std/vfs.nix
            ./std/nix.nix
            ./std/json.nix
            ./std/toml.nix
            ./std/kernel.nix
          ]
          |> bootStd.List.map bootStd.object
        )
        ++ [
          (bootStd.object (
            { self, ... }:
            {
              std.lobby = bootStd.doc "The root lobby object of the current evaluation context." <| self;
            }
          ))
        ]
      )
      |> bootStd.merge.concat
    );
in
# Expose the full Stage-1 `std` as `baseStd` for user modules and forks.
(
  stdLobby
  // {
    __mirror__ = (bootStd.reflect stdLobby) // {
      baseStd = stdLobby.std;
    };
  }
)
|> bootStd.fork (bootStd.object rootModule)
