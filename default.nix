# Pure Self-in-Nix kernel & standard library — zero `nixpkgs/lib`, zero external imports,
# only Nix `builtins`!
#
# Calling `import ./. rootModule` boots a fresh Self lobby with `std` seeded directly
# inside and evaluates `rootModule` (`{ std, self, ... }: ...`) inside it.
# Raw internals are never exposed outside the system — everything inside uses `std`.
rootModule:
let
  # Lazy two-view bootstrap: `rawModules` retains all `std.doc`, `std.raw`, and layered
  # `{ std.<Name> = ...; }` modules for the Self lobby, while `std = (stripSelf rawRoot).std`
  # overlays them into plain functions/values for internal use.
  mergeRec =
    a: b:
    a
    // builtins.mapAttrs (
      k: v:
      if
        builtins.hasAttr k a
        && builtins.isAttrs a.${k}
        && !(builtins.hasAttr "__type__" a.${k})
        && builtins.isAttrs v
        && !(builtins.hasAttr "__type__" v)
      then
        mergeRec a.${k} v
      else
        v
    ) b;

  stripSelf =
    value:
    if !builtins.isAttrs value || builtins.hasAttr "__type__" value then
      value
    else if builtins.hasAttr "_self" value then
      if builtins.hasAttr "_raw" value then
        value._raw
      else if builtins.hasAttr "_merge" value then
        if builtins.length value._merge == 1 then
          stripSelf (builtins.head value._merge)
        else
          builtins.foldl' (acc: x: mergeRec acc (stripSelf x)) { } value._merge
      else
        value
    else
      builtins.mapAttrs (_: stripSelf) value;

  mkDoc =
    text: value:
    (
      if builtins.isAttrs value && builtins.hasAttr "_self" value then
        value
      else
        {
          _self = true;
          _merge = [ value ];
        }
    )
    // {
      _doc = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    };

  rawModules =
    builtins.map (file: import file { inherit std; }) [
      ./std/trivial.nix
      ./std/cmp.nix
      ./std/type.nix
      ./std/bool.nix
      ./std/int.nix
      ./std/float.nix
      ./std/option.nix
      ./std/result.nix
      ./std/list.nix
      ./std/attrs.nix
      ./std/string.nix
      ./std/path.nix
      ./std/json.nix
      ./std/toml.nix
      ./std/semver.nix
      ./std/dag.nix
      ./std/kernel.nix
      ./std/self.nix
    ]
    ++ [
      {
        std.doc = mkDoc "Attaches documentation text to any value or Self object." mkDoc;
        std.eval =
          std.doc
            "Evaluates a root module (`{ std, self, ... }: ...`) inside a fresh Self lobby with `std` pre-seeded."
            (
              module:
              std.trivial.fix (
                root:
                let
                  baseStd = std.kernel.runtime.evalObject {
                    inherit baseStd;
                    root = null;
                    parent = null;
                    path = [ "std" ];
                    defs =
                      rawModules
                      |> std.List.filterMap (std.Attrs.get "std")
                      |> std.merge
                      |> std.kernel.def.discharge { };
                  };
                in
                std.kernel.runtime.evalObject {
                  inherit baseStd root;
                  parent = null;
                  path = [ ];
                  defs = (rawModules ++ [ (std.object module) ]) |> std.merge |> std.kernel.def.discharge { };
                }
              )
            );
      }
    ];

  rawRoot = {
    _self = true;
    _merge = rawModules;
  };

  std = (stripSelf rawRoot).std;
in
std.eval rootModule
