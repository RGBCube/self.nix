{ std, ... }:
{
  std.Path =
    std.doc ''
      Nix path value and filesystem operations (`exists`, `read`, `readTrimmed`, `readLines`, `readDir`, `discover`, `dirOf`, `baseNameOf`, `join`, `toString`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        fitsPath = ./path.nix |> std.test.fits self;
        notString = "./path.nix" |> std.test.notFits self;
        exists = (./path.nix |> self.exists) |> std.test.ok;
        baseNameOf = (./path.nix |> self.baseNameOf) |> std.test.eq "path.nix";
        join = ((./. |> self.join "/path.nix") == ./path.nix) |> std.test.ok;
        readLines =
          (./path.nix |> self.readLines |> std.List.head) |> std.test.eq (std.Option.Some "{ std, ... }:");
        discoverEmptyDir = (./class |> self.discover) |> std.test.eq std.merge.empty;
      }
      <| {
        value- = std.Value.Atom "std.Path";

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
        discover =
          std.doc ''
            Lazily discovers a directory tree of `mod.nix` and `*.mod.nix` files into a Self object hierarchy,
            attaching each node's filesystem path under `org.self.path` mirror metadata.
            Skips dotfiles (`.*`), symlinks, and directories without any `mod.nix` / `*.mod.nix` files.
          ''
          <| (
            let
              loadFile =
                file:
                let
                  raw = import file;
                in
                if raw |> std.Value.lte std.Function then std.object raw else raw;

              walk =
                dir:
                let
                  entries = self.readDir dir;
                  ownDef =
                    (entries |> std.Attrs.get "mod.nix" |> std.Option.any (std.cmp.eq "regular"))
                    |> std.Bool.thenSome (loadFile (dir |> self.join "mod.nix"));
                  children =
                    entries
                    |> std.Attrs.entries
                    |> std.List.filterMap (
                      { name, value }:
                      if name == "mod.nix" || std.String.startsWith "." name then
                        std.Option.None
                      else if value == "directory" then
                        walk (dir |> self.join name)
                        |> std.Option.map (sub: {
                          inherit name;
                          value = sub;
                        })
                      else if value == "regular" && std.String.endsWith ".mod.nix" name then
                        let
                          childName = name |> std.String.stripEnd ".mod.nix" |> std.Option.unwrap';
                          filePath = dir |> self.join name;
                        in
                        std.Option.Some {
                          name = childName;
                          value = std.meta { org.self.path = filePath; } <| loadFile filePath;
                        }
                      else
                        std.Option.None
                    )
                    |> std.Attrs.fromEntries;
                in
                if (ownDef |> std.Value.lte std.Option.None) && std.Attrs.isEmpty children then
                  std.Option.None
                else
                  std.Option.Some (
                    std.meta { org.self.path = dir; }
                    <| ((ownDef |> std.Option.unwrapOr std.merge.empty) |> std.merge children)
                  );
            in
            dir: walk dir |> std.Option.unwrapOr std.merge.empty
          );
        dirOf = builtins.dirOf;
        baseNameOf = builtins.baseNameOf;
        join = std.doc "Joins a relative subpath onto `path` without copying to the store." (
          sub: path: path + "/${sub |> std.String.trimStartMatches "/"}"
        );
        toString = std.doc "Converts `path` to a string without copying it to the Nix store." builtins.toString;
      }
    );
}
