{ std, ... }:
{
  std.Vfs =
    std.doc ''
      Anchored, capability-confined virtual filesystem (`File`, `Dir`, `file`, `dir`, `isFile`, `isDir`, `discover`).

      Directories are lazy Self objects whose slots are their child entries — no unanchored `/foo` paths,
      no string path joining, and no upward `..`/`dirOf` escape. Host Nix directories mount into `std.Vfs`
      via `org.nixos.nix.Path.toVfs`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        memTree = self.dir {
          "mod.nix" = self.file {
            read = "{ root = 1; }\n";
            load = {
              root = 1;
            };
          };
          "sub.mod.nix" = self.file {
            read = "{ std, ... }: { x = 42; }";
            load = { ... }: { x = 42; };
          };
          nested = self.dir {
            "leaf.mod.nix" = self.file {
              read = "{ v = 7; }";
              load = {
                v = 7;
              };
            };
          };
          emptyDir = self.dir { };
          ".hidden.mod.nix" = self.file {
            read = "{ secret = true; }";
            load = {
              secret = true;
            };
          };
          "notes.txt" = self.file {
            read = "hello\nworld\n";
          };
        };
      in
      std.test.suite {
        fileAndDirPredicates =
          (
            self.isDir memTree
            && !self.isFile memTree
            && self.isFile memTree."notes.txt"
            && !self.isDir memTree."notes.txt"
            && self.isDir memTree.nested
          )
          |> std.test.ok;
        fileReadHelpers =
          (
            memTree."notes.txt".readTrimmed == "hello\nworld"
            &&
              memTree."notes.txt".readLines == [
                "hello"
                "world"
              ]
          )
          |> std.test.ok;
        keysExcludeDunder = (std.keysOf memTree.nested) |> std.test.eq [ "leaf.mod.nix" ];
        discoverInMemory =
          let
            mounted = std.lobby |> std.fork { mem = self.discover memTree; };
          in
          (
            mounted.mem.root == 1
            && mounted.mem.sub.x == 42
            && mounted.mem.nested.leaf.v == 7
            && !(mounted.mem |> std.Attrs.containsKey ".hidden")
            && !(mounted.mem |> std.Attrs.containsKey "emptyDir")
            && !(mounted.mem |> std.Attrs.containsKey "notes.txt")
          )
          |> std.test.ok;
        discoverEmptyDir = (self.discover memTree.emptyDir) |> std.test.eq std.merge.empty;
      }
      <| {
        File =
          std.doc "Prototype for a VFS file (`read`, deriving `readTrimmed` and `readLines`)."
          <| std.object (
            { self, std, ... }:
            {
              __vfs__ = "file";
              read = std.Value.abstract std.String;
              readTrimmed = std.atom (self.read |> std.String.stripEnd "\n" |> std.Option.unwrapOr self.read);
              readLines = std.atom (self.read |> std.String.lines);
            }
          );

        Dir =
          std.doc "Prototype for an anchored VFS directory whose regular slots are its child entries."
          <| std.object (
            { ... }:
            {
              __vfs__ = "dir";
            }
          );

        file = std.doc "Constructs a lazy `std.Vfs.File` object from `{ read; ... }` (idempotent)." (
          spec: if self.isFile spec then spec else self.File |> std.fork (spec |> std.Attrs.map std.atom)
        );

        dir =
          std.doc "Constructs a lazy, anchored `std.Vfs.Dir` object from `{ <name> = <File | Dir>; }` (idempotent)."
            (
              entries:
              if self.isDir entries then entries else self.Dir |> std.fork (entries |> std.Attrs.map std.atom)
            );

        isFile = std.doc "Returns whether `node` is a `std.Vfs.File`." (
          node: (node ? __vfs__) && node.__vfs__ == "file"
        );

        isDir = std.doc "Returns whether `node` is a `std.Vfs.Dir`." (
          node: (node ? __vfs__) && node.__vfs__ == "dir"
        );

        discover =
          std.doc ''
            Lazily discovers a `std.Vfs.Dir` tree of `mod.nix` and `*.mod.nix` files into a Self object hierarchy.
            Skips dotfiles (`.*`) and directories without any `mod.nix` / `*.mod.nix` files.
          ''
          <| (
            let
              loadFile =
                file:
                let
                  raw = file.load;
                in
                if raw |> std.Value.lte std.Function then std.object raw else raw;

              walk =
                dir:
                let
                  names = std.keysOf dir;
                  ownDef =
                    ((names |> std.List.contains "mod.nix") && self.isFile dir."mod.nix")
                    |> std.Bool.thenSome (loadFile dir."mod.nix");
                  children =
                    names
                    |> std.List.filterMap (
                      name:
                      let
                        entry = dir.${name};
                      in
                      if name == "mod.nix" || std.String.startsWith "." name then
                        std.Option.None
                      else if self.isDir entry then
                        walk entry
                        |> std.Option.map (sub: {
                          inherit name;
                          value = sub;
                        })
                      else if self.isFile entry && std.String.endsWith ".mod.nix" name then
                        let
                          childName = name |> std.String.stripEnd ".mod.nix" |> std.Option.unwrap';
                        in
                        std.Option.Some {
                          name = childName;
                          value = loadFile entry;
                        }
                      else
                        std.Option.None
                    )
                    |> std.Attrs.fromEntries;
                in
                if (ownDef |> std.Value.lte std.Option.None) && std.Attrs.isEmpty children then
                  std.Option.None
                else
                  std.Option.Some ((ownDef |> std.Option.unwrapOr std.merge.empty) |> std.merge children);
            in
            dir: walk dir |> std.Option.unwrapOr std.merge.empty
          );
      }
    );
}
