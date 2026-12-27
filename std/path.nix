{ std, ... }:
{
  std.Path =
    std.doc ''
      Nix path type and filesystem operations (`exists`, `read`, `readTrimmed`, `readLines`, `readDir`, `dirOf`, `baseName`, `append`, `toString`).
    ''
    <| (
      std.Type "std.Path" builtins.isPath
      // {
        exists = std.doc "Returns whether `path` exists on disk." builtins.pathExists;
        read = std.doc "Reads `path` as a string." builtins.readFile;
        readTrimmed = std.doc "Reads `path` and strips a single trailing newline." (
          path:
          let
            content = builtins.readFile path;
          in
          content |> std.String.stripEnd "\n" |> std.Option.unwrapOr content
        );
        readLines = std.doc "Reads `path` and splits into lines." (
          path: builtins.readFile path |> std.String.lines
        );
        readDir = std.doc "Returns the directory entries of `path` as `{ <name> = \"regular\" | \"directory\" | \"symlink\" | \"unknown\"; }`." builtins.readDir;
        dirOf = builtins.dirOf;
        baseName = builtins.baseNameOf;
        append = std.doc "Appends a relative subpath onto `path` without copying to the store." (
          sub: path: path + "/${sub |> std.String.trimStartMatches "/"}"
        );
        toString = std.doc "Converts `path` to a string without copying it to the Nix store." builtins.toString;
      }
    );
}
