{ std, ... }:
{
  std.String =
    std.doc ''
      String type (`Monoid`, `Ord`) and pipe-last string operations.
    ''
    <| std.object (
      { self, std, ... }:
      let
        lowerChars = self.chars "abcdefghijklmnopqrstuvwxyz";
        upperChars = self.chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        escapeRegex =
          let
            special = self.chars "\\[{()^$?*+|.";
          in
          self.replaceMany special (special |> std.List.map (c: "\\${c}"));
        trimMatch =
          pattern: s:
          s
          |> self.match pattern
          |> std.Option.mapOr "" builtins.head
          |> self.addContextFrom s;
      in
      std.test.suite {
        laws = {
          monoid = std.test.laws std.Monoid self {
            values = [
              ""
              "a"
              "bc"
            ];
          };
          ord = std.test.laws std.Ord self {
            values = [
              ""
              "a"
              "ab"
              "b"
            ];
          };
        };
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
      }
      <| {
        monoid- = std.Monoid;
        ord- = std.Ord;

        append = b: a: a + b;
        compare = std.Ordering.fromCmp;

        slice =
          start: end: s:
          let
            lo = start |> std.Int.max 0;
            len = end - lo;
          in
          builtins.substring lo (if len > 0 then len else 0) s;

        stripStart =
          prefix: s:
          (s |> self.startsWith prefix) |> std.Bool.thenSome (builtins.substring (self.length prefix) (-1) s);
        stripStart' =
          prefix: s:
          s |> self.stripStart prefix |> std.Option.expect' "String.stripStart': missing prefix '${prefix}'";

        stripEnd' =
          suffix: s:
          s |> self.stripEnd suffix |> std.Option.expect' "String.stripEnd': missing suffix '${suffix}'";

        replace = from: to: builtins.replaceStrings [ from ] [ to ];
        replaceMany = builtins.replaceStrings;
        toUpper = self.replaceMany lowerChars upperChars;
        toLower = self.replaceMany upperChars lowerChars;

        chars = s: std.List.generate (i: builtins.substring i 1 s) (self.length s);

        contains = sub: s: self.isEmpty sub || (s |> self.replace sub "") != s;

        split =
          sep: s:
          if self.isEmpty sep then
            self.chars s
          else
            builtins.split (escapeRegex sep) s
            |> std.List.filter (std.Value.lte self)
            |> std.List.map (self.addContextFrom s);

        lines =
          std.doc
            "Splits `s` into lines on `\\n` or `\\r\\n` (matching Rust's `str::lines`: ignores a single trailing newline, preserves bare `\\r`)."
            (
              s:
              if self.isEmpty s then
                std.List.empty
              else
                let
                  trimmed =
                    s
                    |> self.stripEnd "\r\n"
                    |> std.Option.alt (s |> self.stripEnd "\n")
                    |> std.Option.unwrapOr s;
                in
                builtins.split "\r?\n" trimmed
                |> std.List.filter (std.Value.lte self)
                |> std.List.map (self.addContextFrom s)
            );

        words =
          s:
          builtins.split "[ \t\n\r]+" s
          |> std.List.filter (x: (x |> std.Value.lte self) && !self.isEmpty x)
          |> std.List.map (self.addContextFrom s);

        inherit trimMatch;
        trimStart = trimMatch "[ \t\r\n]*(.*)";
        trimEnd = trimMatch "(.*[^ \t\r\n])[ \t\r\n]*";
        trim = trimMatch "[ \t\r\n]*(.*[^ \t\r\n])[ \t\r\n]*";

        trimStartMatches = std.doc "Repeatedly strips literal substring `pat` from the start of `s`." (
          pat: s:
          let
            lenS = self.length s;
            lenP = self.length pat;
            go =
              start:
              if start + lenP <= lenS && builtins.substring start lenP s == pat then
                go (start + lenP)
              else
                builtins.substring start (-1) s;
          in
          if lenP == 0 then s else go 0
        );

        trimEndMatches = std.doc "Repeatedly strips literal substring `pat` from the end of `s`." (
          pat: s:
          let
            lenP = self.length pat;
            go =
              end:
              if end >= lenP && builtins.substring (end - lenP) lenP s == pat then
                go (end - lenP)
              else
                builtins.substring 0 end s;
          in
          if lenP == 0 then s else go (self.length s)
        );

        trimMatches = std.doc "Repeatedly strips literal substring `pat` from both ends of `s`." (
          pat: s: s |> self.trimStartMatches pat |> self.trimEndMatches pat
        );

        trimStartAny = std.doc "Repeatedly strips any substring in list `pats` from the start of `s`." (
          pats: s:
          let
            nonEmpty =
              pats
              |> std.Value.check' (std.List self)
              |> std.List.filter (p: !self.isEmpty p)
              |> std.List.map (p: {
                inherit p;
                len = self.length p;
              });
            lenS = self.length s;
            go =
              start:
              nonEmpty
              |> std.List.find ({ p, len }: start + len <= lenS && builtins.substring start len s == p)
              |> std.Option.match {
                Some = { len, ... }: go (start + len);
                None = std.Function.const (builtins.substring start (-1) s);
              };
          in
          if std.List.isEmpty nonEmpty then s else go 0
        );

        trimEndAny = std.doc "Repeatedly strips any substring in list `pats` from the end of `s`." (
          pats: s:
          let
            nonEmpty =
              pats
              |> std.Value.check' (std.List self)
              |> std.List.filter (p: !self.isEmpty p)
              |> std.List.map (p: {
                inherit p;
                len = self.length p;
              });
            go =
              end:
              nonEmpty
              |> std.List.find ({ p, len }: end >= len && builtins.substring (end - len) len s == p)
              |> std.Option.match {
                Some = { len, ... }: go (end - len);
                None = std.Function.const (builtins.substring 0 end s);
              };
          in
          if std.List.isEmpty nonEmpty then s else go (self.length s)
        );

        trimAny = std.doc "Repeatedly strips any substring in list `pats` from both ends of `s`." (
          pats: s: s |> self.trimStartAny pats |> self.trimEndAny pats
        );

        trimStartBy = std.doc "Repeatedly strips leading 1-char strings matching `pred` from `s`." (
          pred: s:
          let
            lenS = self.length s;
            go =
              start:
              if start < lenS && pred (builtins.substring start 1 s) then
                go (start + 1)
              else
                builtins.substring start (-1) s;
          in
          go 0
        );

        trimEndBy = std.doc "Repeatedly strips trailing 1-char strings matching `pred` from `s`." (
          pred: s:
          let
            go =
              end:
              if end > 0 && pred (builtins.substring (end - 1) 1 s) then
                go (end - 1)
              else
                builtins.substring 0 end s;
          in
          go (self.length s)
        );

        trimBy = std.doc "Repeatedly strips 1-char strings matching `pred` from both ends of `s`." (
          pred: s: s |> self.trimStartBy pred |> self.trimEndBy pred
        );

        addContextFrom =
          std.doc "Copies Nix string context from `src` onto `s` (`s |> String.addContextFrom src`)."
            (src: s: builtins.substring 0 0 src + s);
        hasContext = std.doc "Returns whether `s` carries Nix store string context." builtins.hasContext;
        getContext = std.doc "Returns the Nix string context attrset of `s`." builtins.getContext;
        discardContext = std.doc "Strips all Nix string context from `s` (`builtins.unsafeDiscardStringContext`)." builtins.unsafeDiscardStringContext;
      }
    );
}
