{ std, org }:
std.document ''
  String contract (`Reducible`, `Orderable`, `Displayable`, `Describable`) and pipe-last string operations.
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
  std.test {
    reducible- = std.test.of' std.Reducible;
    orderable- = std.test.of' std.Orderable;
    displayable- = std.test.of' std.Displayable;
    describable- = std.test.of' std.Describable;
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
      splitOnceIndexOfPadIndentDedent =
        ("a=b=c" |> self.splitOnce "=") == std.Option.Some {
          _0 = "a";
          _1 = "b=c";
        }
        &&
          ("a=b=c" |> self.splitLastOnce "=") == std.Option.Some {
            _0 = "a=b";
            _1 = "c";
          }
        && ("abc" |> self.splitOnce "=") == std.Option.None
        && ("abc" |> self.splitLastOnce "=") == std.Option.None
        &&
          ("a,b,c,d" |> self.splitN 2 ",") == [
            "a"
            "b,c,d"
          ]
        &&
          ("a,b,c,d" |> self.splitLastN 2 ",") == [
            "a,b,c"
            "d"
          ]
        &&
          ("a,b" |> self.splitN 5 ",") == [
            "a"
            "b"
          ]
        && ("foobar" |> self.indexOf "oba") == std.Option.Some 2
        && ("foobar" |> self.indexOf "xyz") == std.Option.None
        && ("foobar" |> self.indexOf "") == std.Option.Some 0
        && ("ababa" |> self.lastIndexOf "ba") == std.Option.Some 3
        && ("ababa" |> self.lastIndexOf "z") == std.Option.None
        && ("a-b-c" |> self.replaceFirst "-" "+") == "a+b-c"
        && ("a-b-c-d" |> self.replaceN 2 "-" "+") == "a+b+c-d"
        && ("banana" |> self.countMatches "an") == 2
        && ("aaaa" |> self.countMatches "aa") == 2
        && ("   \t\n" |> self.isBlank)
        && !("  a " |> self.isBlank)
        && ("prefix_one" |> self.commonPrefix "prefix_two") == "prefix_"
        &&
          (
            [
              "foobar"
              "foobaz"
              "fooqux"
            ]
            |> self.commonPrefixAll
          ) == "foo"
        && ("hello.nix" |> self.commonSuffix "world.nix") == ".nix"
        &&
          (
            [
              "a.self.nix"
              "b.self.nix"
              "c.nix"
            ]
            |> self.commonSuffixAll
          ) == ".nix"
        && ("a.b+c" |> self.escapeRegex) == "a\\.b\\+c"
        && ("42" |> self.padStart 5 "0") == "00042"
        && ("42" |> self.padEnd 5 ".") == "42..."
        && ("abcdef" |> self.padStart 3 "0") == "abcdef"
        && ("a\n\nb\n" |> self.indent "  ") == "  a\n\n  b\n"
        && ("  a\n    b\n\n  c" |> self.dedent) == "a\n  b\n\nc"
        |> std.test.ok;
      displayAndDescribe =
        ("hi" |> self.display) == "hi" && ("hi" |> self.describe) == "\"hi\"" |> std.test.ok;
    };
  }
  <| {
    contract- = std.Contract.Atom "std.String";
    reducible- = std.Reducible;
    orderable- = std.Orderable;
    displayable- = std.Displayable;
    describable- = std.Describable;

    display = std.Function.id;
    describe = std.Json.encode;

    empty = "";
    join = std.alias [ "concatStringsSep" ] <| std.__builtins.concatStringsSep;
    length = std.alias [ "stringLength" ] <| std.__builtins.stringLength;

    match =
      std.document
        "Matches an entire string against a POSIX extended regex, returning `Option<[String | org.nixos.nix.Null]>`."
        (pattern: text: std.__builtins.match pattern text |> org.nixos.nix.Null.toOption);

    combine = right: left: left + right;
    append = self.combine;
    isEmpty = text: text |> self.length |> std.Integer.eq 0;
    isBlank = std.document "Returns whether `text` is empty or contains only ASCII whitespace." (
      text: text |> self.trim |> self.isEmpty
    );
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
      std.alias [
        "hasPrefix"
        "isPrefixOf"
      ]
      <| (
        prefix: text:
        let
          prefixLength = self.length prefix;
        in
        self.length text
        |> std.Integer.gte prefixLength
        |> std.Bool.and (text |> self.slice 0 prefixLength |> self.eq prefix)
      );

    endsWith =
      std.alias [
        "hasSuffix"
        "isSuffixOf"
      ]
      <| (
        suffix: text:
        let
          textLength = self.length text;
          suffixLength = self.length suffix;
        in
        textLength
        |> std.Integer.gte suffixLength
        |> std.Bool.and (
          text |> self.slice (textLength |> std.Integer.sub suffixLength) textLength |> self.eq suffix
        )
      );

    stripStart =
      std.alias [
        "stripPrefix"
        "removePrefix"
      ]
      <| (
        prefix: text:
        text
        |> self.startsWith prefix
        |> std.Bool.thenSome (text |> self.slice (self.length prefix) (self.length text))
      );
    stripStart' =
      prefix: text:
      text
      |> self.stripStart prefix
      |> std.Option.expect' "std.String.stripStart': missing prefix '${prefix}'";

    stripEnd =
      std.alias [
        "stripSuffix"
        "removeSuffix"
      ]
      <| (
        suffix: text:
        text
        |> self.endsWith suffix
        |> std.Bool.thenSome (
          text |> self.slice 0 (self.length text |> std.Integer.sub (self.length suffix))
        )
      );
    stripEnd' =
      suffix: text:
      text
      |> self.stripEnd suffix
      |> std.Option.expect' "std.String.stripEnd': missing suffix '${suffix}'";

    replace = from: to: self.replaceMany [ from ] [ to ];
    replaceFirst =
      std.document "Replaces only the first occurrence of `from` with `to`."
      <| (
        from: to: text:
        self.isEmpty from
        |> std.Bool.branch text (
          text |> self.splitOnce from |> std.Option.mapOr text ({ _0, _1 }: "${_0}${to}${_1}")
        )
      );
    replaceN =
      std.document "Replaces at most `limit` occurrences of `from` with `to`."
      <| (
        limit: from: to: text:
        (limit |> std.Integer.lte 0) || self.isEmpty from
        |> std.Bool.branch text (text |> self.splitN (limit |> std.Integer.add 1) from |> self.join to)
      );
    replaceMany = std.alias [ "replaceStrings" ] <| std.__builtins.replaceStrings;
    toUpper = self.replaceMany lowerChars upperChars;
    toLower = self.replaceMany upperChars lowerChars;

    chars =
      std.alias [ "stringToCharacters" ]
      <| (
        text:
        self.length text |> std.List.generate (index: text |> self.slice index (index |> std.Integer.add 1))
      );

    contains =
      std.alias [
        "hasInfix"
        "isInfixOf"
      ]
      <| (
        needle: text: self.isEmpty needle |> std.Bool.or (text |> self.replace needle "" |> self.ne text)
      );

    escapeRegex =
      std.document "Escapes POSIX extended regex metacharacters in `text`."
      <| (
        let
          special = self.chars "\\[{()^$?*+|.";
        in
        self.replaceMany special (special |> std.List.map (char: "\\${char}"))
      );

    split =
      separator: text:
      self.isEmpty separator
      |> std.Bool.branch (self.chars text) (
        std.__builtins.split (self.escapeRegex separator) text
        |> std.List.filter (std.Contract.lte self)
        |> std.List.map (org.nixos.nix.String.copyContextFrom text)
      );

    splitOnce =
      std.document "Splits `text` on the first occurrence of `separator` into `Option (Tuple String String)`."
      <| (
        separator: text:
        self.isEmpty separator
        |> std.Bool.branch (std.Option.Some (std.Tuple.pair "" text)) (
          let
            parts = text |> self.split separator;
          in
          parts
          |> std.List.length
          |> std.Integer.gt 1
          |> std.Bool.thenSome (
            std.Tuple.pair (parts |> std.List.head') (parts |> std.List.tail' |> self.join separator)
          )
        )
      );

    splitLastOnce =
      std.document "Splits `text` on the last occurrence of `separator` into `Option (Tuple String String)`."
      <| std.alias [ "rsplitOnce" ]
      <| (
        separator: text:
        self.isEmpty separator
        |> std.Bool.branch (std.Option.Some (std.Tuple.pair text "")) (
          let
            parts = text |> self.split separator;
          in
          parts
          |> std.List.length
          |> std.Integer.gt 1
          |> std.Bool.thenSome (
            std.Tuple.pair (parts |> std.List.init' |> self.join separator) (parts |> std.List.last')
          )
        )
      );

    splitN =
      std.document "Splits `text` on `separator` into at most `limit` parts."
      <| (
        limit: separator: text:
        std.Bool.cond
          [
            {
              when = limit |> std.Integer.lte 0;
              value = std.List.empty;
            }
            {
              when = limit == 1;
              value = [ text ];
            }
          ]
          (
            let
              parts = text |> self.split separator;
            in
            parts
            |> std.List.length
            |> std.Integer.lte limit
            |> std.Bool.branch parts (
              let
                splitPoint = limit |> std.Integer.sub 1;
              in
              (parts |> std.List.take splitPoint)
              ++ [ (parts |> std.List.drop splitPoint |> self.join separator) ]
            )
          )
      );

    splitLastN =
      std.document "Splits `text` on `separator` from the right into at most `limit` parts (preserving left-to-right order)."
      <| std.alias [ "rsplitN" ]
      <| (
        limit: separator: text:
        std.Bool.cond
          [
            {
              when = limit |> std.Integer.lte 0;
              value = std.List.empty;
            }
            {
              when = limit == 1;
              value = [ text ];
            }
          ]
          (
            let
              parts = text |> self.split separator;
              count = parts |> std.List.length;
            in
            count
            |> std.Integer.lte limit
            |> std.Bool.branch parts (
              let
                headCount = count |> std.Integer.sub limit |> std.Integer.add 1;
              in
              [ (parts |> std.List.take headCount |> self.join separator) ] ++ (parts |> std.List.drop headCount)
            )
          )
      );

    indexOf =
      std.document "Returns the starting offset of the first occurrence of `needle` in `text` as `Option Integer`."
      <| std.alias [ "find" ]
      <| (
        needle: text:
        self.isEmpty needle
        |> std.Bool.branch (std.Option.Some 0) (
          text |> self.splitOnce needle |> std.Option.map ({ _0, ... }: self.length _0)
        )
      );

    lastIndexOf =
      std.document "Returns the starting offset of the last occurrence of `needle` in `text` as `Option Integer`."
      <| std.alias [ "rfind" ]
      <| (
        needle: text:
        self.isEmpty needle
        |> std.Bool.branch (std.Option.Some (self.length text)) (
          text |> self.splitLastOnce needle |> std.Option.map ({ _0, ... }: self.length _0)
        )
      );

    countMatches =
      std.document "Counts non-overlapping occurrences of `needle` in `text`."
      <| (
        needle: text:
        self.isEmpty needle
        |> std.Bool.branch 0 (
          text
          |> self.split needle
          |> std.List.length
          |> std.Integer.sub 1
        )
      );

    commonPrefix =
      std.document "Returns the longest common leading substring of `text` and `other`."
      <| (
        other: text:
        text
        |> self.chars
        |> std.List.commonPrefix (other |> self.chars)
        |> self.join ""
      );

    commonPrefixAll =
      std.document "Returns the longest common prefix across a list of strings."
      <| (
        texts:
        texts
        |> std.List.reduce (acc: item: acc |> self.commonPrefix item)
        |> std.Option.unwrapOr self.empty
      );

    commonSuffix =
      std.document "Returns the longest common trailing substring of `text` and `other`."
      <| (
        other: text:
        text
        |> self.chars
        |> std.List.commonSuffix (other |> self.chars)
        |> self.join ""
      );

    commonSuffixAll =
      std.document "Returns the longest common suffix across a list of strings."
      <| (
        texts:
        texts
        |> std.List.reduce (acc: item: acc |> self.commonSuffix item)
        |> std.Option.unwrapOr self.empty
      );

    padStart =
      std.document "Pads `text` on the start with `pad` up to `width` characters."
      <| std.alias [ "fixedWidthString" ]
      <| (
        width: pad: text:
        let
          missing = width |> std.Integer.sub (self.length text);
        in
        (missing |> std.Integer.lte 0) || self.isEmpty pad
        |> std.Bool.branch text (
          let
            padLength = self.length pad;
            reps =
              missing
              |> std.Integer.add padLength
              |> std.Integer.sub 1
              |> std.Integer.div' padLength;
          in
          (pad |> self.times reps |> self.slice 0 missing) + text
        )
      );

    padEnd =
      std.document "Pads `text` on the end with `pad` up to `width` characters."
      <| (
        width: pad: text:
        let
          missing = width |> std.Integer.sub (self.length text);
        in
        (missing |> std.Integer.lte 0) || self.isEmpty pad
        |> std.Bool.branch text (
          let
            padLength = self.length pad;
            reps =
              missing
              |> std.Integer.add padLength
              |> std.Integer.sub 1
              |> std.Integer.div' padLength;
          in
          text + (pad |> self.times reps |> self.slice 0 missing)
        )
      );

    indent =
      std.document "Prefixes every non-empty line in `text` with `prefix`."
      <| (
        prefix: text:
        self.isEmpty text
        |> std.Bool.branch "" (
          text
          |> self.split "\n"
          |> std.List.map (line: self.isEmpty line |> std.Bool.branch "" "${prefix}${line}")
          |> self.join "\n"
        )
      );

    dedent =
      std.document "Strips the common leading indentation from all non-blank lines in `text`."
      <| std.alias [ "trimIndent" ]
      <| (
        text:
        let
          rawLines = text |> self.split "\n";
          minIndent =
            rawLines
            |> std.List.filter (line: !(line |> self.trim |> self.isEmpty))
            |> std.List.map (line: self.length line |> std.Integer.sub (line |> self.trimStart |> self.length))
            |> std.List.min
            |> std.Option.unwrapOr 0;
        in
        rawLines |> std.List.map (line: line |> self.slice minIndent (self.length line)) |> self.join "\n"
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
            |> std.List.filter (std.Contract.lte self)
            |> std.List.map (org.nixos.nix.String.copyContextFrom text)
          )
        );

    words =
      text:
      std.__builtins.split "[ \t\n\r]+" text
      |> std.List.filter (
        part: part |> std.Contract.lte self |> std.Bool.and (self.isEmpty part |> std.Bool.not)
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
              |> std.Contract.check' (std.List self)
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
              |> std.Contract.check' (std.List self)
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
