{ std, ... }:
{
  org.nixos.nix =
    std.doc ''
      Host Nix VM interop objects (`Null`, `Derivation`, `Path`, `String.{Pure,Contextual,Context}`), quarantined out of platform-agnostic `std`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        nullFits = null |> std.test.fits self.Null;
        nullNotInt = null |> std.test.notFits std.Int;
        nullToOptionNull = (null |> self.Null.toOption) |> std.test.eq std.Option.None;
        nullToOptionValue = (42 |> self.Null.toOption) |> std.test.eq (std.Option.Some 42);
        nullFromOptionNone = (std.Option.None |> self.Null.fromOption) |> std.test.eq null;
        nullFromOptionSome = (std.Option.Some 42 |> self.Null.fromOption) |> std.test.eq 42;

        derivationFits =
          {
            type = "derivation";
            name = "fake";
          }
          |> std.test.fits self.Derivation;
        nonDerivationRejected = { type = "other"; } |> std.test.notFits self.Derivation;

        pathFits = ./nix.nix |> std.test.fits self.Path;
        pathNotString = "./nix.nix" |> std.test.notFits self.Path;
        pathExists = (./nix.nix |> self.Path.exists) |> std.test.ok;
        pathBaseNameOf = (./nix.nix |> self.Path.baseNameOf) |> std.test.eq "nix.nix";
        pathJoin = ((./. |> self.Path.join "/nix.nix") == ./nix.nix) |> std.test.ok;
        pathReadLines =
          (./nix.nix |> self.Path.readLines |> std.List.head) |> std.test.eq (std.Option.Some "{ std, ... }:");
        pathToVfs =
          let
            dir = self.Path.toVfs ./.;
          in
          (
            std.Vfs.isDir dir
            && std.Vfs.isFile dir."nix.nix"
            && (dir."nix.nix".readLines |> std.List.head) == std.Option.Some "{ std, ... }:"
            && std.Vfs.isDir dir.class
          )
          |> std.test.ok;

        pureStringFits = "hello" |> std.test.fits self.String.Pure;
        pureStringNotContextual = "hello" |> std.test.notFits self.String.Contextual;
        pureFitsString = self.String.Pure |> std.test.fits std.String;
        contextualFitsString = self.String.Contextual |> std.test.fits std.String;
        contextSchemaAccepts =
          {
            "/nix/store/00000000000000000000000000000000-foo.drv" = {
              outputs = [ "out" ];
            };
          }
          |> std.test.fits self.String.Context;
        contextSchemaRejectsBad =
          {
            "/nix/store/00000000000000000000000000000000-foo.drv" = {
              outputs = [ 123 ];
            };
          }
          |> std.test.notFits self.String.Context;
        emptyContext = ("hello" |> self.String.getContext) |> std.test.eq { };
        discardContextPreservesText = ("hello" |> self.String.discardContext) |> std.test.eq "hello";
      }
      <| {
        Null =
          std.doc "Nix `null` value schema and `Option` conversion (`toOption`, `fromOption`)."
          <| std.object (
            { std, ... }:
            {
              value- = std.Value.Atom "org.nixos.nix.Null";

              toOption = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

              fromOption = std.Option.match {
                Some = std.Function.id;
                None = std.Function.const null;
              };
            }
          );

        Derivation =
          std.doc "Nix derivation lattice schema (implicitly treated as an atom)."
          <| (std.Any |> std.Value.Refine "org.nixos.nix.Derivation" std.atom.implicit.derivation);

        Path =
          std.doc ''
            Host Nix `path` atom type and filesystem FFI (`exists`, `read`, `readTrimmed`, `readLines`, `readDir`, `dirOf`, `baseNameOf`, `join`, `toString`, `toVfs`).
          ''
          <| std.object (
            { self, std, ... }:
            {
              value- = std.Value.Atom "org.nixos.nix.Path";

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
              readDir =
                std.doc
                  "Returns the directory entries of `path` as `{ <name> = \"regular\" | \"directory\" | \"symlink\" | \"unknown\"; }`."
                  builtins.readDir;
              dirOf = builtins.dirOf;
              baseNameOf = builtins.baseNameOf;
              join = std.doc "Joins a relative subpath onto `path` without copying to the store." (
                sub: path: path + "/${sub |> std.String.trimStartMatches "/"}"
              );
              toString = std.doc "Converts `path` to a string without copying it to the Nix store." builtins.toString;

              toVfs =
                std.doc
                  "Mounts a Nix directory path as a lazy, capability-confined `std.Vfs.Dir` tree (skipping symlinks)."
                  (
                    dir:
                    self.readDir dir
                    |> std.Attrs.entries
                    |> std.List.filterMap (
                      { name, value }:
                      if value == "directory" then
                        std.Option.Some {
                          inherit name;
                          value = self.toVfs (dir |> self.join name);
                        }
                      else if value == "regular" then
                        let
                          filePath = dir |> self.join name;
                        in
                        std.Option.Some {
                          inherit name;
                          value = std.Vfs.file {
                            read = builtins.readFile filePath;
                            load = import filePath;
                          };
                        }
                      else
                        std.Option.None
                    )
                    |> std.Attrs.fromEntries
                    |> std.Vfs.dir
                  );
            }
          );

        String =
          std.doc ''
            Nix string context types (`Pure`, `Contextual`, `Context`) and context operations (`hasContext`, `getContext`, `copyContextFrom`, `discardContext`, `appendContext`).
          ''
          <| std.object (
            { std, ... }:
            {
              value- = std.Value.Atom "std.String";

              Pure = std.String |> std.Value.Refine "org.nixos.nix.String.Pure" (s: !builtins.hasContext s);

              Contextual = std.String |> std.Value.Refine "org.nixos.nix.String.Contextual" builtins.hasContext;

              Context = std.Attrs (
                std.Value.Attrs {
                  optional = {
                    path = std.Bool;
                    allOutputs = std.Bool;
                    outputs = std.List std.String;
                  };
                }
              );

              hasContext = builtins.hasContext;
              getContext = builtins.getContext;
              copyContextFrom = src: s: builtins.substring 0 0 src + s;
              discardContext = builtins.unsafeDiscardStringContext;
              appendContext = ctx: s: builtins.appendContext s ctx;
            }
          );
      }
    );
}
