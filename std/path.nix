{ std, ... }:
{
  std.Path =
    std.doc ''
      Nix path type and filesystem operations (`exists`, `read`, `readTrimmed`, `readLines`, `readDir`, `dirOf`, `baseName`, `append`, `toString`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        memberOf = ./path.nix |> std.test.subtypes self;
        notString = "./path.nix" |> std.test.notSubtypes self;
        exists = (./path.nix |> self.exists) |> std.test.ok;
        baseName = (./path.nix |> self.baseName) |> std.test.eq "path.nix";
        append = ((./. |> self.append "/path.nix") == ./path.nix) |> std.test.ok;
        readLines =
          (./path.nix |> self.readLines |> std.List.head) |> std.test.eq (std.Option.Some "{ std, ... }:");
      }
      <| {
        type- = std.Type.Basic "path";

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
