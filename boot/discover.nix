# Inherent `self`-delimiter directory discovery for Stage-0 boot (`boot/default.nix`) and `std.Filesystem.discover`.
#
# Parses `<path>.self.<label>.nix` (splitting stem on `.` at the first `"self"` segment):
#   - segments before `"self"` -> nested slot path relative to current directory
#   - segments after `"self"`  -> organizational label (ignored for path; merged via `std.kernel.expression.merge`)
#   - no `"self"` segment (or dotfile) -> ignored (plain `.nix` file)
{ std }:
let
  moduleScope =
    let
      allow = [
        "true"
        "false"
        "null"
        "throw"
      ];
      deny = name: throw "self.nix: ambient '${name}' is disabled in modules; use std";
      denied =
        builtins.attrNames builtins
        |> std.List.flatMap (
          name:
          (
            !(std.List.contains name allow)
            |> std.Bool.branch [
              {
                inherit name;
                value = deny name;
              }
            ] std.List.empty
          )
          ++ [
            {
              name = "__${name}";
              value = deny "__${name}";
            }
          ]
        )
        |> std.Attrs.fromEntries;
    in
    denied
    // {
      __sub =
        left: right: (left == 0) |> std.Bool.branch (builtins.sub 0 right) (deny "-");
    };

  parseSelfFile =
    name:
    if std.String.startsWith "." name then
      std.Option.None
    else
      name
      |> std.String.stripEnd ".nix"
      |> std.Option.flatMap (
        stem:
        let
          parts = stem |> std.String.split ".";
        in
        parts
        |> std.List.enumerate
        |> std.List.find ({ value, ... }: value == "self")
        |> std.Option.map ({ index, ... }: parts |> std.List.take index)
      );

  nestPath =
    path: value:
    if std.List.isEmpty path then
      value
    else
      { ${std.List.head' path} = nestPath (std.List.tail' path) value; };

  walkWith =
    {
      entries,
      load,
      onDirectory ? (_: std.Function.id),
      onFile ? (_: std.Function.id),
    }:
    let
      wrapModule = raw: if builtins.isFunction raw then std.kernel.expression.module raw else raw;

      walk =
        prefix: directory:
        let
          definitions =
            entries directory
            |> std.List.filterMap (
              {
                name,
                kind,
                value,
              }:
              let
                entryPath = if prefix == "" then name else "${prefix}/${name}";
              in
              if std.String.startsWith "." name then
                std.Option.None
              else if kind == "directory" then
                walk entryPath value
                |> onDirectory entryPath
                |> std.Option.map (subtree: {
                  ${name} = subtree;
                })
              else if kind == "file" then
                parseSelfFile name
                |> std.Option.map (
                  relativePath: nestPath relativePath (wrapModule (load value) |> onFile entryPath)
                )
              else
                std.Option.None
            );
        in
        if std.List.isEmpty definitions then
          std.Option.None
        else
          std.Option.Some (
            definitions
            |> std.List.fold std.kernel.expression.empty (
              acc: item: acc |> std.kernel.expression.merge item
            )
          );
    in
    directory: walk "" directory |> std.Option.unwrapOr std.kernel.expression.empty;
in
{
  std.kernel = {
    moduleScope = std.kernel.expression.atom moduleScope;

    discover =
      std.callable (
        walkWith {
          entries =
            directory:
            builtins.readDir directory
            |> std.Attrs.entries
            |> std.List.filterMap (
              { name, value }:
              if value == "directory" then
                std.Option.Some {
                  inherit name;
                  kind = "directory";
                  value = directory + "/${name}";
                }
              else if value == "regular" then
                std.Option.Some {
                  inherit name;
                  kind = "file";
                  value = directory + "/${name}";
                }
              else
                std.Option.None
            );
          load = filePath: builtins.scopedImport moduleScope filePath;
        }
      )
      // {
        inherit
          parseSelfFile
          nestPath
          walkWith
          ;
      };
  };
}
