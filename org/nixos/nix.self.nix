{ std }:
std.document ''
  Host Nix VM interop objects (`Null`, `Derivation`, `Path`, `String.{Pure,Contextual,Context}`, `eval`), quarantined out of platform-agnostic `std`.
''
<| std.define (
  self:
  std.test {
    nullFits = null |> std.test.fits self.Null;
    nullNotInteger = null |> std.test.notFits std.Integer;
    nullToOptionNull = null |> self.Null.toOption |> std.test.eq std.Option.None;
    nullToOptionValue = 42 |> self.Null.toOption |> std.test.eq (std.Option.Some 42);
    nullFromOptionNone = std.Option.None |> self.Null.fromOption |> std.test.eq null;
    nullFromOptionSome = std.Option.Some 42 |> self.Null.fromOption |> std.test.eq 42;
    nullFromOptionRejectsSomeNull = std.Option.Some null |> self.Null.fromOption |> std.test.throws;
    nullAsNonNullRejectsNull = null |> self.Null.asNonNull.build |> std.test.throws;
    nullNonNullContract =
      (42 |> std.Contract.lte self.Null.NonNull) && !(null |> std.Contract.lte self.Null.NonNull)
      |> std.test.ok;
    nullAsNonNullPrism = {
      prism- = std.test.of' std.Optic.Prism;
      target = self.Null.asNonNull;
      values = [
        null
        0
        42
      ];
      parts = [
        0
        42
      ];
    };
    nullAsOptionIso = {
      iso- = std.test.of' std.Optic.Iso;
      target = self.Null.asOption;
      values = [
        null
        0
        42
      ];
      targets = [
        std.Option.None
        (std.Option.Some 0)
        (std.Option.Some 42)
      ];
    };
    nullAsDefaultIso = {
      iso- = std.test.of' std.Optic.Iso;
      target = self.Null.asDefault 0;
      values = [
        null
        1
        42
      ];
      targets = [
        0
        1
        42
      ];
    };

    derivationFits =
      {
        type = "derivation";
        name = "fake";
      }
      |> std.test.fits self.Derivation;
    nonDerivationRejected = { type = "other"; } |> std.test.notFits self.Derivation;

    pathFits = ./nix.self.nix |> std.test.fits self.Path;
    pathNotString = "./nix.self.nix" |> std.test.notFits self.Path;
    pathExists = ./nix.self.nix |> self.Path.exists |> std.test.ok;
    pathBaseNameOf = ./nix.self.nix |> self.Path.baseNameOf |> std.test.eq "nix.self.nix";
    pathJoin = (./. |> self.Path.join "/nix.self.nix") == ./nix.self.nix |> std.test.ok;
    pathReadLines =
      ./nix.self.nix
      |> self.Path.readLines
      |> std.List.head
      |> std.test.eq (std.Option.Some "{ std }:");
    pathToFs =
      let
        dir = self.Path.toFs ./..;
      in
      (dir |> std.Contract.lte std.fs.Dir)
      && (dir.nixos |> std.Contract.lte std.fs.Dir)
      && (dir.nixos."nix.self.nix" |> std.Contract.lte std.fs.File)
      && (dir.nixos."nix.self.nix".readLines |> std.List.head) == std.Option.Some "{ std }:"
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
    emptyContext = "hello" |> self.String.getContext |> std.test.eq { };
    discardContextPreservesText = "hello" |> self.String.discardContext |> std.test.eq "hello";

    evalTryOk = 42 |> self.eval.try |> std.test.eq (std.Option.Some 42);
    evalTryThrows = throw "boom" |> self.eval.try |> std.test.eq std.Option.None;
    evalAddErrorContextPreservesValue =
      42 |> self.eval.addErrorContext "while testing" |> std.test.eq 42;
    evalAddErrorContextPropagatesThrow =
      throw "boom" |> self.eval.addErrorContext "while testing" |> std.test.throws;
    evalAttrPosPresent =
      {
        present = 1;
      }
      |> self.eval.attrPos "present"
      |> std.test.fits (
        std.Option.Some (
          std.Contract.Attrs {
            fields = {
              file = std.String;
              line = std.Integer;
              column = std.Integer;
            };
          }
        )
      );
    evalAttrPosMissing = { present = 1; } |> self.eval.attrPos "missing" |> std.test.eq std.Option.None;
    evalInPureModeFitsBool = self.eval.inPureMode |> std.test.fits std.Bool;
  }
  <| {
    Null =
      std.document "Nix `null` value contract, `NonNull` refinement, and `Option`/optic views (`toOption`, `fromOption`, `asNonNull`, `asOption`, `asDefault`)."
      <| std.define (self: {
        contract- = std.Contract.Atom "org.nixos.nix.Null";

        NonNull = std.Any |> std.Contract.Refine "org.nixos.nix.Null.NonNull" (std.cmp.ne null);

        toOption = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

        fromOption =
          option:
          option
          |> std.Contract.check' (std.Option self.NonNull)
          |> std.Option.match {
            Some = std.Function.id;
            None = std.Function.const null;
          };

        asNonNull = std.atom (std.Optic.Prism self.toOption (std.Contract.check' self.NonNull));

        asOption = std.atom (std.Optic.Iso self.toOption self.fromOption);

        asDefault =
          default:
          std.Optic.Iso (value: value |> self.toOption |> std.Option.unwrapOr default) (
            value: value == default |> std.Bool.branch null value
          );
      });

    Derivation =
      std.document "Nix derivation contract (implicitly treated as an atom)."
      <| (std.Any |> std.Contract.Refine "org.nixos.nix.Derivation" std.atom.implicit.derivation);

    Path =
      std.document ''
        Host Nix `path` atom contract and filesystem FFI (`exists`, `read`, `readTrimmed`, `readLines`, `readDir`, `dirOf`, `baseNameOf`, `join`, `display`, `describe`, `toFs`).
      ''
      <| std.define (self: {
        contract- = std.Contract.Atom "org.nixos.nix.Path";
        displayable- = std.Displayable;
        describable- = std.Describable;

        exists = std.document "Returns whether `path` exists on disk." std.__builtins.pathExists;
        read = std.document "Reads `path` as a string." std.__builtins.readFile;
        readTrimmed = std.document "Reads `path` and strips a single trailing newline." (
          path:
          let
            content = self.read path;
          in
          content |> std.String.stripEnd "\n" |> std.Option.unwrapOr content
        );
        readLines = std.document "Reads `path` and splits into lines." (
          path: self.read path |> std.String.lines
        );
        readDir = std.document "Returns the directory entries of `path` as `{ <name> = \"regular\" | \"directory\" | \"symlink\" | \"unknown\"; }`." std.__builtins.readDir;
        dirOf = std.__builtins.dirOf;
        baseNameOf = std.__builtins.baseNameOf;
        join = std.document "Joins a relative subpath onto `path` without copying to the store." (
          sub: path: path + "/${sub |> std.String.trimStartMatches "/"}"
        );
        display = std.document "Converts `path` to a string without copying it to the Nix store." std.__builtins.toString;
        describe = self.display;

        toFs =
          std.document
            "Mounts a Nix directory path as a lazy, capability-confined `std.fs.Dir` tree (skipping symlinks)."
            (
              dir:
              self.readDir dir
              |> std.Attrs.entries
              |> std.List.filterMap (
                { name, value }:
                std.Attrs.get value {
                  directory = {
                    inherit name;
                    value = self.toFs (dir |> self.join name);
                  };
                  regular =
                    let
                      filePath = dir |> self.join name;
                    in
                    {
                      inherit name;
                      value = std.fs.file {
                        read = self.read filePath;
                        load = std.__builtins.scopedImport std.kernel.__moduleScope filePath;
                      };
                    };
                }
              )
              |> std.Attrs.fromEntries
              |> std.fs.dir
            );
      });

    String =
      std.document ''
        Nix string context contracts (`Pure`, `Contextual`, `Context`) and context operations (`hasContext`, `getContext`, `copyContextFrom`, `discardContext`, `appendContext`).
      ''
      <| std.define (self: {
        contract- = std.Contract.Atom "std.String";

        Pure = std.String |> std.Contract.Refine "org.nixos.nix.String.Pure" (text: !self.hasContext text);

        Contextual = std.String |> std.Contract.Refine "org.nixos.nix.String.Contextual" self.hasContext;

        Context = std.Attrs (
          std.Contract.Attrs {
            optional = {
              path = std.Bool;
              allOutputs = std.Bool;
              outputs = std.List std.String;
            };
          }
        );

        hasContext = std.__builtins.hasContext;
        getContext = std.__builtins.getContext;
        copyContextFrom = source: text: (source |> std.String.slice 0 0) + text;
        discardContext = std.__builtins.unsafeDiscardStringContext;
        appendContext = context: text: std.__builtins.appendContext text context;
      });

    eval =
      std.document ''
        Host Nix evaluator reflection and error-context hooks (`addErrorContext`, `try`, `attrPos`, `inPureMode`).
      ''
      <| {
        addErrorContext = std.document "Prepends `message` to Nix evaluation error traces while evaluating `value` (`value |> org.nixos.nix.eval.addErrorContext message`)." std.__builtins.addErrorContext;

        try =
          std.document
            "Catches `throw`/`assert` while forcing `value` to WHNF, returning `Option` (`Some value` or `None`)."
            (value: std.__builtins.tryEval value |> ({ success, value }: success |> std.Bool.thenSome value));

        attrPos =
          std.document
            "Returns source location `{ file; line; column; }` of attribute `key` in `attrs` as `Option` (`builtins.unsafeGetAttrPos`)."
            (key: attrs: std.__builtins.unsafeGetAttrPos key attrs |> self.Null.toOption);

        inPureMode = std.document "Whether the host Nix evaluator is running in pure evaluation mode." (
          !std.__builtins ? currentSystem
        );
      };
  }
)
