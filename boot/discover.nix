# Inherent `self`-delimiter directory discovery for Stage-0 boot (`boot/default.nix`).
#
# Parses `<path>.self.<label>.nix` (splitting stem on `.` at the first `"self"` segment):
#   - segments before `"self"` -> nested slot path relative to current directory
#   - segments after `"self"`  -> organizational label (ignored for path; merged via `std.kernel.expr.merge`)
#   - no `"self"` segment (or dotfile) -> ignored (plain `.nix` file)
{ std }:
let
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

  loadFile =
    filePath:
    let
      loaded = import filePath;
    in
    if builtins.isFunction loaded then std.kernel.expr.module loaded else loaded;

  walk =
    dir:
    let
      definitions =
        builtins.readDir dir
        |> std.Attrs.entries
        |> std.List.filterMap (
          { name, value }:
          if std.String.startsWith "." name then
            std.Option.None
          else if value == "directory" then
            walk (dir + "/${name}")
            |> std.Option.map (subtree: {
              ${name} = subtree;
            })
          else if value == "regular" then
            parseSelfFile name
            |> std.Option.map (relativePath: nestPath relativePath (loadFile (dir + "/${name}")))
          else
            std.Option.None
        );
    in
    if std.List.isEmpty definitions then
      std.Option.None
    else
      std.Option.Some (
        definitions |> std.List.fold std.kernel.expr.empty (acc: item: acc |> std.kernel.expr.merge item)
      );
in
dir: walk dir |> std.Option.unwrapOr std.kernel.expr.empty
