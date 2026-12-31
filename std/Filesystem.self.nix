{ std, org }:
std.document ''
  Anchored, capability-confined virtual filesystem (`File`, `Dir`, `file`, `dir`, `isFile`, `isDir`, `discover`).

  Directories are lazy Self objects whose slots are their child entries — no unanchored `/foo` paths,
  no string path joining, and no upward `..`/`dirOf` escape. Host Nix directories mount into `std.Filesystem`
  via `org.nixos.nix.Path.toFilesystem`.
''
<| std.object (
  self:
  let
    memTree = self.dir {
      "self.nix" = self.file {
        read = "{ root = 1; }\n";
        load = {
          root = 1;
        };
      };
      "self.extra.nix" = self.file {
        read = "{ extra = 2; }";
        load = {
          extra = 2;
        };
      };
      "sub.self.nix" = self.file {
        read = "{ ... }: { x = 42; }";
        load = { ... }: { x = 42; };
      };
      "sub.self.more.nix" = self.file {
        read = "{ y = 9; }";
        load = {
          y = 9;
        };
      };
      nested = self.dir {
        "a.b.self.nix" = self.file {
          read = "{ v = 7; }";
          load = {
            v = 7;
          };
        };
      };
      emptyDir = self.dir { };
      ".hidden.self.nix" = self.file {
        read = "{ secret = true; }";
        load = {
          secret = true;
        };
      };
      "plain.nix" = self.file {
        read = "{ ignored = true; }";
        load = {
          ignored = true;
        };
      };
      "notes.txt" = self.file {
        read = "hello\nworld\n";
      };
    };
  in
  std.test.suite {
    fileAndDirPredicates =
      self.isDir memTree
      && !self.isFile memTree
      && self.isFile memTree."notes.txt"
      && !self.isDir memTree."notes.txt"
      && self.isDir memTree.nested
      |> std.test.ok;
    fileReadHelpers =
      memTree."notes.txt".readTrimmed == "hello\nworld"
      &&
        memTree."notes.txt".readLines == [
          "hello"
          "world"
        ]
      |> std.test.ok;
    keysExcludeInternal = memTree.nested |> std.Attrs.keys |> std.test.eq [ "a.b.self.nix" ];
    discoverInMemory =
      let
        mounted = std.evaluate { mem = self.discover memTree; };
      in
      mounted.mem.root == 1
      && mounted.mem.extra == 2
      && mounted.mem.sub.x == 42
      && mounted.mem.sub.y == 9
      && mounted.mem.nested.a.b.v == 7
      && !(mounted.mem |> std.Attrs.containsKey ".hidden")
      && !(mounted.mem |> std.Attrs.containsKey "plain")
      && !(mounted.mem |> std.Attrs.containsKey "emptyDir")
      && !(mounted.mem |> std.Attrs.containsKey "notes.txt")
      |> std.test.ok;
    discoverEmptyDir = self.discover memTree.emptyDir |> std.test.eq std.merge.empty;
  }
  <| {
    File =
      std.document "Prototype for a `std.Filesystem` file (`read`, deriving `readTrimmed` and `readLines`)."
      <| std.metadata { std.Filesystem.kind = "file"; }
      <| std.object (self: {
        read = std.Value.abstract std.String;
        readTrimmed = std.atom (
          let
            content = self.read |> std.Value.check' std.String;
          in
          content |> std.String.stripEnd "\n" |> std.Option.unwrapOr content
        );
        readLines = std.atom (self.read |> std.Value.check' std.String |> std.String.lines);
      });

    Dir =
      std.document "Prototype for an anchored `std.Filesystem` directory whose regular slots are its child entries."
      <| std.metadata { std.Filesystem.kind = "dir"; }
      <| { };

    file =
      std.document "Constructs a lazy `std.Filesystem.File` object from `{ read; ... }` (idempotent)."
        (
          std.Function.applyIfNotBy self.isFile (
            spec:
            std.evaluate (
              std.metadata { std.Filesystem.kind = "file"; }
              <| ({ prototype- = self.File; } // (spec |> std.Attrs.map std.atom))
            )
          )
        );

    dir =
      std.document
        "Constructs a lazy, anchored `std.Filesystem.Dir` object from `{ <name> = <File | Dir>; }` (idempotent)."
        (
          std.Function.applyIfNotBy self.isDir (
            entries:
            std.evaluate (
              std.metadata { std.Filesystem.kind = "dir"; }
              <| ({ prototype- = self.Dir; } // (entries |> std.Attrs.map std.atom))
            )
          )
        );

    isFile = std.document "Returns whether `node` is a `std.Filesystem.File`." (
      node:
      node
      |> std.metadataOf
      |> std.Option.mapOr false (metadata: metadata.std.Filesystem.kind or null == "file")
    );

    isDir = std.document "Returns whether `node` is a `std.Filesystem.Dir`." (
      node:
      node
      |> std.metadataOf
      |> std.Option.mapOr false (metadata: metadata.std.Filesystem.kind or null == "dir")
    );

    discover =
      std.document ''
        Lazily discovers a `std.Filesystem.Dir` tree of `self`-delimited Nix files (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`) into a Self object hierarchy.
        Skips dotfiles (`.*`), plain `.nix` files without a `self` segment, and empty directories.
      ''
      <| std.kernel.discover.walkWith {
        onDirectory = path: org.nixos.nix.eval.addErrorContext "while discovering '${path}'";
        onFile = path: org.nixos.nix.eval.addErrorContext "while discovering '${path}'";
        entries =
          directory:
          directory
          |> std.Attrs.entries
          |> std.List.filterMap (
            { name, value }:
            std.Option.anyOf [
              (
                self.isDir value
                |> std.Bool.thenSome {
                  inherit name value;
                  kind = "directory";
                }
              )
              (
                self.isFile value
                |> std.Bool.thenSome {
                  inherit name value;
                  kind = "file";
                }
              )
            ]
          );
        load = file: file.load;
      };
  }
)
