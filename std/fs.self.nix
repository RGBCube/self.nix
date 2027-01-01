{ std, org }:
std.document ''
  Anchored, capability-confined virtual filesystem (`File`, `Dir`, `file`, `dir`, `kind`, `discover`).

  Directories are lazy Self objects whose slots are their child entries — no unanchored `/foo` paths,
  no string path joining, and no upward `..`/`dirOf` escape. Host Nix directories mount into `std.fs`
  via `org.nixos.nix.Path.toFs`.
''
<| std.alias [ "Filesystem" ]
<| std.define (
  self:
  std.test (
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
        "lazy.txt" = self.file {
          read = throw "must stay lazy on contract check";
        };
      };
    in
    {
      fileAndDirContracts =
        (memTree |> std.Contract.lte self.Dir)
        && !(memTree |> std.Contract.lte self.File)
        && (memTree."notes.txt" |> std.Contract.lte self.File)
        && !(memTree."notes.txt" |> std.Contract.lte self.Dir)
        && (memTree."lazy.txt" |> std.Contract.lte self.File)
        && (memTree.nested |> std.Contract.lte self.Dir)
        && !(42 |> std.Contract.lte self.File)
        && !(42 |> std.Contract.lte self.Dir)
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
          mounted = std.object { mem = self.discover memTree; };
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
  )
  <| {
    kind =
      std.document "Metadata annotation tagging a `std.fs` node's kind (`\"file\"` or `\"dir\"`)."
      <| {
        annotation- = std.Annotation;
      };

    File =
      std.document "Contract & prototype for a `std.fs` file (`read`, deriving `readTrimmed` and `readLines`)."
      <| self.kind "file"
      <| {
        contract- = std.Contract.Refine "std.fs.File" (
          node: node |> self.kind.of |> std.cmp.eq (std.Option.Some "file")
        ) std.Any;

        prototype- = std.define (fileSelf: {
          read = std.Contract.abstract std.String;
          readTrimmed = std.atom (
            fileSelf.read == std.Contract.Abstract
            |> std.Bool.branch std.Contract.Abstract (
              let
                content = fileSelf.read |> std.Contract.check' std.String;
              in
              content
              |> std.String.stripEnd "\r\n"
              |> std.Option.or (content |> std.String.stripEnd "\n")
              |> std.Option.unwrapOr content
            )
          );
          readLines = std.atom (
            fileSelf.read == std.Contract.Abstract
            |> std.Bool.branch std.Contract.Abstract (
              fileSelf.read |> std.Contract.check' std.String |> std.String.lines
            )
          );
        });
      };

    Dir =
      std.document "Contract for an anchored `std.fs` directory whose regular slots are its child entries."
      <| self.kind "dir"
      <| {
        contract- = std.Contract.Refine "std.fs.Dir" (
          node: node |> self.kind.of |> std.cmp.eq (std.Option.Some "dir")
        ) std.Any;
      };

    file = std.document "Constructs a lazy `std.fs.File` object from `{ read; ... }` (idempotent)." (
      std.Function.applyIfNotBy (node: std.object.is node && (node |> std.Contract.lte self.File)) (
        spec:
        std.object (
          self.kind "file" <| ({ file- = self.File.prototype-; } // (spec |> std.Attrs.map std.atom))
        )
      )
    );

    dir =
      std.document
        "Constructs a lazy, anchored `std.fs.Dir` object from `{ <name> = <File | Dir>; }` (idempotent)."
        (
          std.Function.applyIfNotBy (node: std.object.is node && (node |> std.Contract.lte self.Dir)) (
            entries: std.object (self.kind "dir" <| (entries |> std.Attrs.map std.atom))
          )
        );

    discover =
      std.document ''
        Lazily discovers a `std.fs.Dir` tree of `self`-delimited Nix files (`self.nix`, `self.<label>.nix`, `<path>.self.<label>.nix`) into a Self object hierarchy.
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
                value
                |> std.Contract.lte self.Dir
                |> std.Bool.thenSome {
                  inherit name value;
                  kind = "directory";
                }
              )
              (
                value
                |> std.Contract.lte self.File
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
