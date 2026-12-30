# Inherent `self`-delimiter directory discovery for Stage-0 boot (`boot/default.nix`).
#
# Parses `<path>.self.<label>.nix` (splitting stem on `.` at the first `"self"` segment):
#   - segments before `"self"` -> nested slot path relative to current directory
#   - segments after `"self"`  -> organizational label (ignored for path; merged via `kernel.merge`)
#   - no `"self"` segment (or dotfile) -> ignored (plain `.nix` file)
prelude: kernel:
let
  parseSelfFile =
    name:
    if prelude.String.startsWith "." name then
      prelude.Option.None
    else
      prelude.String.stripEnd ".nix" name
      |> prelude.Option.flatMap (
        stem:
        let
          parts = prelude.String.splitDot stem;
        in
        parts
        |> prelude.List.findIndex (part: part == "self")
        |> prelude.Option.map (index: prelude.List.take index parts)
      );

  nestPath =
    path: value:
    if prelude.List.isEmpty path then
      value
    else
      { ${prelude.List.head' path} = nestPath (prelude.List.tail' path) value; };

  loadFile =
    filePath:
    let
      loaded = import filePath;
    in
    if builtins.isFunction loaded then kernel.module loaded else loaded;

  walk =
    dir:
    let
      definitions =
        builtins.readDir dir
        |> prelude.Attrs.entries
        |> prelude.List.filterMap (
          { name, value }:
          if prelude.String.startsWith "." name then
            prelude.Option.None
          else if value == "directory" then
            walk (dir + "/${name}")
            |> prelude.Option.map (subtree: {
              ${name} = subtree;
            })
          else if value == "regular" then
            parseSelfFile name
            |> prelude.Option.map (relativePath: nestPath relativePath (loadFile (dir + "/${name}")))
          else
            prelude.Option.None
        );
    in
    if prelude.List.isEmpty definitions then
      prelude.Option.None
    else
      prelude.Option.Some (
        definitions |> prelude.List.fold kernel.empty (acc: item: acc |> kernel.merge item)
      );
in
dir: walk dir |> prelude.Option.unwrapOr kernel.empty
