{ std, ... }:
{
  std.String =
    std.doc ''
      String type (`Reducible`, `Orderable`) and pipe-last string operations.
    ''
    <| std.object (
      {
        self,
        std,
        org,
        ...
      }:
      let
        lowerChars = self.chars "abcdefghijklmnopqrstuvwxyz";
        upperChars = self.chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        trimMatch =
          pattern: s:
          s
          |> self.match pattern
          |> std.Option.mapOr "" std.List.head'
          |> org.nixos.nix.String.copyContextFrom s;
      in
      std.test.suite {
        reducible- = std.test.specOf std.Reducible;
        orderable- = std.test.specOf std.Orderable;
        target = self;
        values = [
          ""
          "a"
          "ab"
          "b"
        ];

        cases = {
          slice = ("abcdef" |> self.slice 1 4) |> std.test.eq "bcd";
          stripStart = ("hello world" |> self.stripStart "hello ") |> std.test.eq (std.Option.Some "world");
          stripEnd = ("hello.nix" |> self.stripEnd ".nix") |> std.test.eq (std.Option.Some "hello");
          caseConv = ("Hello" |> self.toUpper |> self.toLower) |> std.test.eq "hello";
          contains = ("foobar" |> self.contains "oba") |> std.test.ok;
          split =
            ("a,b,c" |> self.split ",")
            |> std.test.eq [
              "a"
              "b"
              "c"
            ];
          lines =
            ("a\nb\r\nc\n" |> self.lines)
            |> std.test.eq [
              "a"
              "b"
              "c"
            ];
          linesEmpty = ("" |> self.lines) |> std.test.eq std.List.empty;
          words =
            ("  foo\tbar\nbaz " |> self.words)
            |> std.test.eq [
              "foo"
              "bar"
              "baz"
            ];
          trim = ("  hi \n" |> self.trim) |> std.test.eq "hi";
          trimMatches = ("///foo///" |> self.trimMatches "/") |> std.test.eq "foo";
          trimAny =
            (
              ".rs.foo.nix"
              |> self.trimAny [
                ".rs"
                ".nix"
                "."
              ]
            )
            |> std.test.eq "foo";
          trimBy = ("0004200" |> self.trimBy (std.cmp.eq "0")) |> std.test.eq "42";
          times = ("ab" |> self.times 3) |> std.test.eq "ababab";
        };
      }
      <| {
        value- = std.Value.Atom "std.String";
        reducible- = std.Reducible;
        orderable- = std.Orderable;

        match =
          std.doc
            "Matches an entire string against a POSIX extended regex, returning `Option<[String | org.nixos.nix.Null]>`."
            (pattern: s: builtins.match pattern s |> org.nixos.nix.Null.toOption);

        append = b: a: a + b;
        isEmpty = s: s |> self.length |> std.Int.eq 0;
        compare = std.Ordering.fromCmp;
        inherit (std.cmp) eq lt;

        slice =
          start: end: s:
          let
            lo = start |> std.Int.max 0;
            len = (end |> std.Int.sub lo) |> std.Int.max 0;
          in
          builtins.substring lo len s;

        startsWith =
          prefix: s:
          let
            lenP = self.length prefix;
          in
          (self.length s |> std.Int.gte lenP) |> std.Bool.and ((s |> self.slice 0 lenP) |> self.eq prefix);

        endsWith =
          suffix: s:
          let
            lenS = self.length s;
            lenP = self.length suffix;
          in
          (lenS |> std.Int.gte lenP)
          |> std.Bool.and ((s |> self.slice (lenS |> std.Int.sub lenP) lenS) |> self.eq suffix);

        stripStart =
          prefix: s:
          (s |> self.startsWith prefix)
          |> std.Bool.thenSome (s |> self.slice (self.length prefix) (self.length s));
        stripStart' =
          prefix: s:
          s |> self.stripStart prefix |> std.Option.expect' "String.stripStart': missing prefix '${prefix}'";

        stripEnd =
          suffix: s:
          (s |> self.endsWith suffix)
          |> std.Bool.thenSome (s |> self.slice 0 (self.length s |> std.Int.sub (self.length suffix)));
        stripEnd' =
          suffix: s:
          s |> self.stripEnd suffix |> std.Option.expect' "String.stripEnd': missing suffix '${suffix}'";

        replace = from: to: builtins.replaceStrings [ from ] [ to ];
        replaceMany = builtins.replaceStrings;
        toUpper = self.replaceMany lowerChars upperChars;
        toLower = self.replaceMany upperChars lowerChars;

        chars = s: std.List.generate (i: s |> self.slice i (i |> std.Int.add 1)) (self.length s);

        contains =
          sub: s:
          self.isEmpty sub |> std.Bool.or ((s |> self.replace sub "") |> self.ne s);

        split =
          let
            special = self.chars "\\[{()^$?*+|.";
            escapeRegex = self.replaceMany special (special |> std.List.map (c: "\\${c}"));
          in
          sep: s:
          self.isEmpty sep
          |> std.Bool.branch (self.chars s) (
            builtins.split (escapeRegex sep) s
            |> std.List.filter (std.Value.lte self)
            |> std.List.map (org.nixos.nix.String.copyContextFrom s)
          );

        lines =
          std.doc
            "Splits `s` into lines on `\\n` or `\\r\\n` (matching Rust's `str::lines`: ignores a single trailing newline, preserves bare `\\r`)."
            (
              s:
              self.isEmpty s
              |> std.Bool.branch std.List.empty (
                let
                  trimmed =
                    s
                    |> self.stripEnd "\r\n"
                    |> std.Option.or (s |> self.stripEnd "\n")
                    |> std.Option.unwrapOr s;
                in
                builtins.split "\r?\n" trimmed
                |> std.List.filter (std.Value.lte self)
                |> std.List.map (org.nixos.nix.String.copyContextFrom s)
              )
            );

        words =
          s:
          builtins.split "[ \t\n\r]+" s
          |> std.List.filter (x: (x |> std.Value.lte self) |> std.Bool.and (self.isEmpty x |> std.Bool.not))
          |> std.List.map (org.nixos.nix.String.copyContextFrom s);

        trimStart = trimMatch "[ \t\r\n]*(.*)";
        trimEnd = trimMatch "(.*[^ \t\r\n])[ \t\r\n]*";
        trim = trimMatch "[ \t\r\n]*(.*[^ \t\r\n])[ \t\r\n]*";

        trimStartMatches = std.doc "Repeatedly strips literal substring `pat` from the start of `s`." (
          pat:
          std.Function.applyIfNot (self.isEmpty pat) (
            std.Function.fix (go: s: s |> self.stripStart pat |> std.Option.mapOr s go)
          )
        );

        trimEndMatches = std.doc "Repeatedly strips literal substring `pat` from the end of `s`." (
          pat:
          std.Function.applyIfNot (self.isEmpty pat) (
            std.Function.fix (go: s: s |> self.stripEnd pat |> std.Option.mapOr s go)
          )
        );

        trimMatches = std.doc "Repeatedly strips literal substring `pat` from both ends of `s`." (
          pat: s: s |> self.trimStartMatches pat |> self.trimEndMatches pat
        );

        trimStartAny = std.doc "Repeatedly strips any substring in list `pats` from the start of `s`." (
          pats:
          let
            nonEmpty =
              pats |> std.Value.check' (std.List self) |> std.List.filter (p: self.isEmpty p |> std.Bool.not);
          in
          std.Function.applyIfNot (std.List.isEmpty nonEmpty) (
            std.Function.fix (
              go: s:
              nonEmpty |> std.List.findMap (p: s |> self.stripStart p) |> std.Option.mapOr s go
            )
          )
        );

        trimEndAny = std.doc "Repeatedly strips any substring in list `pats` from the end of `s`." (
          pats:
          let
            nonEmpty =
              pats |> std.Value.check' (std.List self) |> std.List.filter (p: self.isEmpty p |> std.Bool.not);
          in
          std.Function.applyIfNot (std.List.isEmpty nonEmpty) (
            std.Function.fix (
              go: s:
              nonEmpty |> std.List.findMap (p: s |> self.stripEnd p) |> std.Option.mapOr s go
            )
          )
        );

        trimAny = std.doc "Repeatedly strips any substring in list `pats` from both ends of `s`." (
          pats: s: s |> self.trimStartAny pats |> self.trimEndAny pats
        );

        trimStartBy = std.doc "Repeatedly strips leading 1-char strings matching `pred` from `s`." (
          pred:
          std.Function.fix (
            go: s:
            (self.isEmpty s |> std.Bool.not |> std.Bool.and (pred (s |> self.slice 0 1)))
            |> std.Bool.branch (go (s |> self.slice 1 (self.length s))) s
          )
        );

        trimEndBy = std.doc "Repeatedly strips trailing 1-char strings matching `pred` from `s`." (
          pred:
          std.Function.fix (
            go: s:
            let
              n = self.length s;
            in
            ((n |> std.Int.gt 0) |> std.Bool.and (pred (s |> self.slice (n |> std.Int.sub 1) n)))
            |> std.Bool.branch (go (s |> self.slice 0 (n |> std.Int.sub 1))) s
          )
        );

        trimBy = std.doc "Repeatedly strips 1-char strings matching `pred` from both ends of `s`." (
          pred: s: s |> self.trimStartBy pred |> self.trimEndBy pred
        );
      }
    );
}
