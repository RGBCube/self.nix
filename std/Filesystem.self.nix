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
    keysExcludeInternal = (memTree.nested |> std.Attrs.keys) |> std.test.eq [ "a.b.self.nix" ];
    discoverInMemory =
      let
        mounted = std.evaluate { mem = self.discover memTree; };
      in
      (
        mounted.mem.root == 1
        && mounted.mem.extra == 2
        && mounted.mem.sub.x == 42
        && mounted.mem.sub.y == 9
        && mounted.mem.nested.a.b.v == 7
        && !(mounted.mem |> std.Attrs.containsKey ".hidden")
        && !(mounted.mem |> std.Attrs.containsKey "plain")
        && !(mounted.mem |> std.Attrs.containsKey "emptyDir")
        && !(mounted.mem |> std.Attrs.containsKey "notes.txt")
      )
      |> std.test.ok;
    discoverEmptyDir = (self.discover memTree.emptyDir) |> std.test.eq std.merge.empty;
  }
  <| {
    File =
      std.document "Prototype for a `std.Filesystem` file (`read`, deriving `readTrimmed` and `readLines`)."
      <| std.object (self: {
        __filesystem = "file";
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
      <| {
        __filesystem = "dir";
      };

    file =
      std.document "Constructs a lazy `std.Filesystem.File` object from `{ read; ... }` (idempotent)."
        (
          spec:
          if self.isFile spec then
            spec
          else
            std.evaluate ({ prototype- = self.File; } // (spec |> std.Attrs.map std.atom))
        );

    dir =
      std.document
        "Constructs a lazy, anchored `std.Filesystem.Dir` object from `{ <name> = <File | Dir>; }` (idempotent)."
        (
          entries:
          if self.isDir entries then
            entries
          else
            std.evaluate ({ prototype- = self.Dir; } // (entries |> std.Attrs.map std.atom))
        );

    isFile = std.document "Returns whether `node` is a `std.Filesystem.File`." (
      node: (node ? __filesystem) && node.__filesystem == "file"
    );

    isDir = std.document "Returns whether `node` is a `std.Filesystem.Dir`." (
      node: (node ? __filesystem) && node.__filesystem == "dir"
    );

    discover =
      std.document ''
        Lazily discovers a `std.Filesystem.Dir` tree of `self`-delimited Nix files (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`) into a Self object hierarchy.
        Skips dotfiles (`.*`), plain `.nix` files without a `self` segment, and empty directories.
      ''
      <| (
        let
          loadFile =
            file:
            let
              raw = file.load;
            in
            if builtins.isFunction raw then std.module raw else raw;

          walk =
            prefix: dir:
            let
              definitions =
                dir
                |> std.Attrs.keys
                |> std.List.filterMap (
                  name:
                  let
                    entry = dir.${name};
                    entryPath = if prefix == "" then name else "${prefix}/${name}";
                  in
                  if std.String.startsWith "." name then
                    std.Option.None
                  else if self.isDir entry then
                    walk entryPath entry
                    |> org.nixos.nix.eval.addErrorContext "while discovering '${entryPath}'"
                    |> std.Option.map (sub: {
                      ${name} = sub;
                    })
                  else if self.isFile entry then
                    parseSelfFile name
                    |> std.Option.map (
                      relativePath:
                      nestPath relativePath (
                        loadFile entry |> org.nixos.nix.eval.addErrorContext "while discovering '${entryPath}'"
                      )
                    )
                  else
                    std.Option.None
                );
            in
            if std.List.isEmpty definitions then
              std.Option.None
            else
              std.Option.Some (std.merge.concat definitions);
        in
        dir: walk "" dir |> std.Option.unwrapOr std.merge.empty
      );
  }
)
