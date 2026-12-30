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
std.document ''
  String type (`Reducible`, `Orderable`) and pipe-last string operations.
''
<| std.test.suite {
  reducible- = (std.metadataOf std.Reducible).std.test.spec;
  orderable- = (std.metadataOf std.Orderable).std.test.spec;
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

  empty = "";
  join = builtins.concatStringsSep;
  length = builtins.stringLength;

  match =
    std.document
      "Matches an entire string against a POSIX extended regex, returning `Option<[String | org.nixos.nix.Null]>`."
      (pattern: s: builtins.match pattern s |> org.nixos.nix.Null.toOption);

  combine = b: a: a + b;
  append = self.combine;
  isEmpty = s: s |> self.length |> std.Integer.eq 0;
  compare = std.Ordering.fromCompare;
  inherit (std.cmp) eq lt;

  slice =
    start: end: s:
    let
      lo = start |> std.Integer.max 0;
      length = (end |> std.Integer.sub lo) |> std.Integer.max 0;
    in
    builtins.substring lo length s;

  startsWith =
    prefix: s:
    let
      lengthPrefix = self.length prefix;
    in
    (self.length s |> std.Integer.gte lengthPrefix)
    |> std.Bool.and ((s |> self.slice 0 lengthPrefix) |> self.eq prefix);

  endsWith =
    suffix: s:
    let
      lengthText = self.length s;
      lengthPrefix = self.length suffix;
    in
    (lengthText |> std.Integer.gte lengthPrefix)
    |> std.Bool.and (
      (s |> self.slice (lengthText |> std.Integer.sub lengthPrefix) lengthText) |> self.eq suffix
    );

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
    |> std.Bool.thenSome (s |> self.slice 0 (self.length s |> std.Integer.sub (self.length suffix)));
  stripEnd' =
    suffix: s:
    s |> self.stripEnd suffix |> std.Option.expect' "String.stripEnd': missing suffix '${suffix}'";

  replace = from: to: builtins.replaceStrings [ from ] [ to ];
  replaceMany = builtins.replaceStrings;
  toUpper = self.replaceMany lowerChars upperChars;
  toLower = self.replaceMany upperChars lowerChars;

  chars =
    s: std.List.generate (index: s |> self.slice index (index |> std.Integer.add 1)) (self.length s);

  contains = sub: s: self.isEmpty sub |> std.Bool.or ((s |> self.replace sub "") |> self.ne s);

  split =
    let
      special = self.chars "\\[{()^$?*+|.";
      escapeRegex = self.replaceMany special (special |> std.List.map (c: "\\${c}"));
    in
    separator: s:
    self.isEmpty separator
    |> std.Bool.branch (self.chars s) (
      builtins.split (escapeRegex separator) s
      |> std.List.filter (std.Value.lte self)
      |> std.List.map (org.nixos.nix.String.copyContextFrom s)
    );

  lines =
    std.document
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

  trimStartMatches =
    std.document "Repeatedly strips literal substring `pattern` from the start of `s`."
      (
        pattern:
        std.Function.applyIfNot (self.isEmpty pattern) (
          std.Function.fix (go: s: s |> self.stripStart pattern |> std.Option.mapOr s go)
        )
      );

  trimEndMatches = std.document "Repeatedly strips literal substring `pattern` from the end of `s`." (
    pattern:
    std.Function.applyIfNot (self.isEmpty pattern) (
      std.Function.fix (go: s: s |> self.stripEnd pattern |> std.Option.mapOr s go)
    )
  );

  trimMatches = std.document "Repeatedly strips literal substring `pattern` from both ends of `s`." (
    pattern: s: s |> self.trimStartMatches pattern |> self.trimEndMatches pattern
  );

  trimStartAny =
    std.document "Repeatedly strips any substring in list `patterns` from the start of `s`."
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
            go: s: nonEmpty |> std.List.findMap (pattern: s |> self.stripStart pattern) |> std.Option.mapOr s go
          )
        )
      );

  trimEndAny =
    std.document "Repeatedly strips any substring in list `patterns` from the end of `s`."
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
            go: s: nonEmpty |> std.List.findMap (pattern: s |> self.stripEnd pattern) |> std.Option.mapOr s go
          )
        )
      );

  trimAny = std.document "Repeatedly strips any substring in list `patterns` from both ends of `s`." (
    patterns: s: s |> self.trimStartAny patterns |> self.trimEndAny patterns
  );

  trimStartBy = std.document "Repeatedly strips leading 1-char strings matching `pred` from `s`." (
    pred:
    std.Function.fix (
      go: s:
      (self.isEmpty s |> std.Bool.not |> std.Bool.and (pred (s |> self.slice 0 1)))
      |> std.Bool.branch (go (s |> self.slice 1 (self.length s))) s
    )
  );

  trimEndBy = std.document "Repeatedly strips trailing 1-char strings matching `pred` from `s`." (
    pred:
    std.Function.fix (
      go: s:
      let
        length = self.length s;
      in
      (
        (length |> std.Integer.gt 0)
        |> std.Bool.and (pred (s |> self.slice (length |> std.Integer.sub 1) length))
      )
      |> std.Bool.branch (go (s |> self.slice 0 (length |> std.Integer.sub 1))) s
    )
  );

  trimBy = std.document "Repeatedly strips 1-char strings matching `pred` from both ends of `s`." (
    pred: s: s |> self.trimStartBy pred |> self.trimEndBy pred
  );
}
