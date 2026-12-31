{ std, org }:
std.document ''
  String type (`Reducible`, `Orderable`, `Displayable`, `Describable`) and pipe-last string operations.
''
<| std.define (
  self:
  let
    lowerChars = self.chars "abcdefghijklmnopqrstuvwxyz";
    upperChars = self.chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    trimMatch =
      pattern: text:
      text
      |> self.match pattern
      |> std.Option.mapOr "" std.List.head'
      |> org.nixos.nix.String.copyContextFrom text;
  in
  std.test.suite {
    reducible- = std.test.spec.of' std.Reducible;
    orderable- = std.test.spec.of' std.Orderable;
    displayable- = std.test.spec.of' std.Displayable;
    describable- = std.test.spec.of' std.Describable;
    target = self;
    values = [
      ""
      "a"
      "ab"
      "b"
    ];

    cases = {
      slice = "abcdef" |> self.slice 1 4 |> std.test.eq "bcd";
      stripStart = "hello world" |> self.stripStart "hello " |> std.test.eq (std.Option.Some "world");
      stripEnd = "hello.nix" |> self.stripEnd ".nix" |> std.test.eq (std.Option.Some "hello");
      caseConv =
        "Hello"
        |> self.toUpper
        |> self.toLower
        |> std.test.eq "hello";
      contains = "foobar" |> self.contains "oba" |> std.test.ok;
      split =
        "a,b,c"
        |> self.split ","
        |> std.test.eq [
          "a"
          "b"
          "c"
        ];
      lines =
        "a\nb\r\nc\n"
        |> self.lines
        |> std.test.eq [
          "a"
          "b"
          "c"
        ];
      linesEmpty = "" |> self.lines |> std.test.eq std.List.empty;
      words =
        "  foo\tbar\nbaz "
        |> self.words
        |> std.test.eq [
          "foo"
          "bar"
          "baz"
        ];
      trim = "  hi \n" |> self.trim |> std.test.eq "hi";
      trimMatches = "///foo///" |> self.trimMatches "/" |> std.test.eq "foo";
      trimAny =
        ".rs.foo.nix"
        |> self.trimAny [
          ".rs"
          ".nix"
          "."
        ]
        |> std.test.eq "foo";
      trimBy = "0004200" |> self.trimBy (std.cmp.eq "0") |> std.test.eq "42";
      times = "ab" |> self.times 3 |> std.test.eq "ababab";
      displayAndDescribe =
        ("hi" |> self.display) == "hi" && ("hi" |> self.describe) == "\"hi\"" |> std.test.ok;
    };
  }
  <| {
    value- = std.Value.Atom "std.String";
    reducible- = std.Reducible;
    orderable- = std.Orderable;
    displayable- = std.Displayable;
    describable- = std.Describable;

    display = std.Function.id;
    describe = std.Json.encode;

    empty = "";
    join = std.__builtins.concatStringsSep;
    length = std.__builtins.stringLength;

    match =
      std.document
        "Matches an entire string against a POSIX extended regex, returning `Option<[String | org.nixos.nix.Null]>`."
        (pattern: text: std.__builtins.match pattern text |> org.nixos.nix.Null.toOption);

    combine = right: left: left + right;
    append = self.combine;
    isEmpty = text: text |> self.length |> std.Integer.eq 0;
    compare = std.Ordering.fromCompare;
    inherit (std.cmp) eq lt;

    slice =
      start: end: text:
      let
        lo = start |> std.Integer.max 0;
        length = end |> std.Integer.sub lo |> std.Integer.max 0;
      in
      std.__builtins.substring lo length text;

    startsWith =
      prefix: text:
      let
        prefixLength = self.length prefix;
      in
      self.length text
      |> std.Integer.gte prefixLength
      |> std.Bool.and (text |> self.slice 0 prefixLength |> self.eq prefix);

    endsWith =
      suffix: text:
      let
        textLength = self.length text;
        suffixLength = self.length suffix;
      in
      textLength
      |> std.Integer.gte suffixLength
      |> std.Bool.and (
        text |> self.slice (textLength |> std.Integer.sub suffixLength) textLength |> self.eq suffix
      );

    stripStart =
      prefix: text:
      text
      |> self.startsWith prefix
      |> std.Bool.thenSome (text |> self.slice (self.length prefix) (self.length text));
    stripStart' =
      prefix: text:
      text
      |> self.stripStart prefix
      |> std.Option.expect' "std.String.stripStart': missing prefix '${prefix}'";

    stripEnd =
      suffix: text:
      text
      |> self.endsWith suffix
      |> std.Bool.thenSome (
        text |> self.slice 0 (self.length text |> std.Integer.sub (self.length suffix))
      );
    stripEnd' =
      suffix: text:
      text
      |> self.stripEnd suffix
      |> std.Option.expect' "std.String.stripEnd': missing suffix '${suffix}'";

    replace = from: to: self.replaceMany [ from ] [ to ];
    replaceMany = std.__builtins.replaceStrings;
    toUpper = self.replaceMany lowerChars upperChars;
    toLower = self.replaceMany upperChars lowerChars;

    chars =
      text:
      std.List.generate (index: text |> self.slice index (index |> std.Integer.add 1)) (self.length text);

    contains =
      needle: text: self.isEmpty needle |> std.Bool.or (text |> self.replace needle "" |> self.ne text);

    split =
      let
        special = self.chars "\\[{()^$?*+|.";
        escapeRegex = self.replaceMany special (special |> std.List.map (char: "\\${char}"));
      in
      separator: text:
      self.isEmpty separator
      |> std.Bool.branch (self.chars text) (
        std.__builtins.split (escapeRegex separator) text
        |> std.List.filter (std.Value.lte self)
        |> std.List.map (org.nixos.nix.String.copyContextFrom text)
      );

    lines =
      std.document
        "Splits `text` into lines on `\\n` or `\\r\\n` (matching Rust's `str::lines`: ignores a single trailing newline, preserves bare `\\r`)."
        (
          text:
          !self.isEmpty text
          |> std.Bool.thenList (
            let
              trimmed =
                text
                |> self.stripEnd "\r\n"
                |> std.Option.or (text |> self.stripEnd "\n")
                |> std.Option.unwrapOr text;
            in
            std.__builtins.split "\r?\n" trimmed
            |> std.List.filter (std.Value.lte self)
            |> std.List.map (org.nixos.nix.String.copyContextFrom text)
          )
        );

    words =
      text:
      std.__builtins.split "[ \t\n\r]+" text
      |> std.List.filter (
        part: part |> std.Value.lte self |> std.Bool.and (self.isEmpty part |> std.Bool.not)
      )
      |> std.List.map (org.nixos.nix.String.copyContextFrom text);

    trimStart = trimMatch "[ \t\r\n]*(.*)";
    trimEnd = trimMatch "(.*[^ \t\r\n])[ \t\r\n]*";
    trim = trimMatch "[ \t\r\n]*(.*[^ \t\r\n])[ \t\r\n]*";

    trimStartMatches =
      std.document "Repeatedly strips literal substring `pattern` from the start of `text`."
        (
          pattern:
          std.Function.applyIfNot (self.isEmpty pattern) (
            std.Function.fix (step: text: text |> self.stripStart pattern |> std.Option.mapOr text step)
          )
        );

    trimEndMatches =
      std.document "Repeatedly strips literal substring `pattern` from the end of `text`."
        (
          pattern:
          std.Function.applyIfNot (self.isEmpty pattern) (
            std.Function.fix (step: text: text |> self.stripEnd pattern |> std.Option.mapOr text step)
          )
        );

    trimMatches =
      std.document "Repeatedly strips literal substring `pattern` from both ends of `text`."
        (pattern: text: text |> self.trimStartMatches pattern |> self.trimEndMatches pattern);

    trimStartAny =
      std.document "Repeatedly strips any substring in list `patterns` from the start of `text`."
        (
          patterns:
          let
            nonEmpty =
              patterns
              |> std.Value.check' (std.List self)
              |> std.List.filter (pattern: self.isEmpty pattern |> std.Bool.not);
          in
          std.Function.applyIfNot (std.List.isEmpty nonEmpty) (
            std.Function.fix (
              step: text:
              nonEmpty
              |> std.List.findMap (pattern: text |> self.stripStart pattern)
              |> std.Option.mapOr text step
            )
          )
        );

    trimEndAny =
      std.document "Repeatedly strips any substring in list `patterns` from the end of `text`."
        (
          patterns:
          let
            nonEmpty =
              patterns
              |> std.Value.check' (std.List self)
              |> std.List.filter (pattern: self.isEmpty pattern |> std.Bool.not);
          in
          std.Function.applyIfNot (std.List.isEmpty nonEmpty) (
            std.Function.fix (
              step: text:
              nonEmpty |> std.List.findMap (pattern: text |> self.stripEnd pattern) |> std.Option.mapOr text step
            )
          )
        );

    trimAny =
      std.document "Repeatedly strips any substring in list `patterns` from both ends of `text`."
        (patterns: text: text |> self.trimStartAny patterns |> self.trimEndAny patterns);

    trimStartBy = std.document "Repeatedly strips leading 1-char strings matching `pred` from `text`." (
      pred:
      std.Function.fix (
        step: text:
        self.isEmpty text
        |> std.Bool.not
        |> std.Bool.and (pred (text |> self.slice 0 1))
        |> std.Bool.branch (step (text |> self.slice 1 (self.length text))) text
      )
    );

    trimEndBy = std.document "Repeatedly strips trailing 1-char strings matching `pred` from `text`." (
      pred:
      std.Function.fix (
        step: text:
        let
          length = self.length text;
        in
        length
        |> std.Integer.gt 0
        |> std.Bool.and (pred (text |> self.slice (length |> std.Integer.sub 1) length))
        |> std.Bool.branch (step (text |> self.slice 0 (length |> std.Integer.sub 1))) text
      )
    );

    trimBy = std.document "Repeatedly strips 1-char strings matching `pred` from both ends of `text`." (
      pred: text: text |> self.trimStartBy pred |> self.trimEndBy pred
    );
  }
)
