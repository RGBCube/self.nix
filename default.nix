# Pure Self-in-Nix kernel & standard library — zero `nixpkgs/lib`, zero external imports,
# only Nix `builtins`!
#
# Two-stage architecture:
#   Stage 0 (`boot/`): minimal pure-Nix seed needed to boot the Self evaluator & type lattice.
#   Stage 1 (`std/`):  full Self-hosted standard library (algebraic classes, in-system tests,
#                      rich data types) evaluated BY the Self kernel itself!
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
        && !(builtins.hasAttr "__lattice__" a.${k})
        && builtins.isAttrs v
        && !(builtins.hasAttr "__tag__" v)
        && !(builtins.hasAttr "__lattice__" v)
      then
        mergeRec a.${k} v
      else
        v
    ) b;

  stripSelf =
    let
      isEmptyMerge =
        value:
        builtins.isAttrs value
        && builtins.hasAttr "_self" value
        && !(builtins.hasAttr "_merge" value)
        && !(builtins.hasAttr "_object" value)
        && !(builtins.hasAttr "_resend" value)
        && !(builtins.hasAttr "_atom" value);

      isParentKey =
        name:
        let
          len = builtins.stringLength name;
        in
        len > 0 && builtins.substring (len - 1) 1 name == "-";
    in
    value:
    if
      !builtins.isAttrs value || builtins.hasAttr "__tag__" value || builtins.hasAttr "__lattice__" value
    then
      value
    else if builtins.hasAttr "_self" value then
      if builtins.hasAttr "_atom" value then
        value._atom
      else if builtins.hasAttr "_merge" value then
        let
          m = value._merge;
        in
        if isEmptyMerge m.fst then
          stripSelf m.snd
        else if isEmptyMerge m.snd then
          stripSelf m.fst
        else
          mergeRec (stripSelf m.fst) (stripSelf m.snd)
      else
        { }
    else
      let
        keys = builtins.attrNames value;
        parentKeys = builtins.filter isParentKey keys;
        ownKeys = builtins.filter (k: !isParentKey k) keys;
        parents = builtins.foldl' (acc: k: mergeRec acc (stripSelf value.${k})) { } parentKeys;
        own = builtins.listToAttrs (
          builtins.map (name: {
            inherit name;
            value = stripSelf value.${name};
          }) ownKeys
        );
      in
      mergeRec parents own;

  # Stage 0: minimal pure-Nix bootstrap seed.
  bootModules =
    builtins.map
      (
        file:
        import file {
          std = bootStd;
          org = bootRoot.org;
        }
      )
      [
        ./boot/function.nix
        ./boot/cmp.nix
        ./boot/value.nix
        ./boot/bool.nix
        ./boot/option.nix
        ./boot/result.nix
        ./boot/list.nix
        ./boot/attrs.nix
        ./boot/string.nix
        ./boot/nix.nix
        ./boot/kernel.nix
        ./boot/self.nix
      ];

  bootRoot = builtins.foldl' (acc: m: mergeRec acc (stripSelf m)) { } bootModules;
  bootStd = bootRoot.std;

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
            ./std/test.nix
            ./std/class/eq.nix
            ./std/class/ord.nix
            ./std/class/semigroup.nix
            ./std/class/monoid.nix
            ./std/class/lattice.nix
            ./std/class/functor.nix
            ./std/class/applicative.nix
            ./std/class/monad.nix
            ./std/class/alternative.nix
            ./std/class/foldable.nix
            ./std/class/traversable.nix
            ./std/class/codec.nix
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
            ./std/path.nix
            ./std/nix.nix
            ./std/json.nix
            ./std/toml.nix
            ./std/value.nix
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
