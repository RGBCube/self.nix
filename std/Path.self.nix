{ std }:
std.document ''
  Root-relative slot/object path (`List String`, rendered as `$` / `$.a.b`), implementing `Reducible`, `Orderable`, and `Codec`.
''
<| std.define (
  self:
  std.test {
    reducible- = std.test.of' std.Reducible;
    orderable- = std.test.of' std.Orderable;
    codec- = std.test.of' std.Codec;
    displayable- = std.test.of' std.Displayable;
    describable- = std.test.of' std.Describable;
    target = self;
    values = [
      [ ]
      [ "a" ]
      [
        "a"
        "b"
      ]
      [ "b" ]
    ];

    cases = {
      fitsPath =
        [
          "std"
          "Path"
        ]
        |> std.test.fits self;
      fitsListOfString = self |> std.test.fits (std.List std.String);
      rejectsNonStringSegment = [ 1 ] |> std.test.notFits self;
      isRoot = (self.root |> self.isRoot) && !([ "a" ] |> self.isRoot) |> std.test.ok;
      childAndAppend =
        (self.root |> self.child "a" |> self.child "b") == [
          "a"
          "b"
        ]
        &&
          (
            [ "a" ]
            |> self.append [
              "b"
              "c"
            ]
          ) == [
            "a"
            "b"
            "c"
          ]
        |> std.test.ok;
      parentAndLeaf =
        (self.root |> self.parent) == std.Option.None
        && (self.root |> self.leaf) == std.Option.None
        &&
          (
            [
              "a"
              "b"
            ]
            |> self.parent
          ) == std.Option.Some [ "a" ]
        &&
          (
            [
              "a"
              "b"
            ]
            |> self.leaf
          ) == std.Option.Some "b"
        && ([ "a" ] |> self.parent') == self.root
        && ([ "a" ] |> self.leaf') == "a"
        |> std.test.ok;
      parentAndLeafBangThrowOnRoot = {
        parentThrows = self.root |> self.parent' |> std.test.throws;
        leafThrows = self.root |> self.leaf' |> std.test.throws;
      };
      startsWithEndsWithAndStrip = {
        matches =
          (
            [
              "a"
              "b"
              "c"
            ]
            |> self.startsWith [
              "a"
              "b"
            ]
          )
          && ([ "a" ] |> self.startsWith self.root)
          && !(
            [ "a" ]
            |> self.startsWith [
              "a"
              "b"
            ]
          )
          &&
            (
              [
                "a"
                "b"
                "c"
              ]
              |> self.stripStart [
                "a"
                "b"
              ]
            ) == std.Option.Some [ "c" ]
          &&
            (
              [
                "a"
                "b"
                "c"
              ]
              |> self.stripStart' [
                "a"
                "b"
              ]
            ) == [ "c" ]
          &&
            (
              [ "a" ]
              |> self.stripStart [
                "a"
                "b"
              ]
            ) == std.Option.None
          &&
            (
              [
                "a"
                "b"
                "c"
              ]
              |> self.endsWith [
                "b"
                "c"
              ]
            )
          && ([ "a" ] |> self.endsWith self.root)
          && !(
            [ "a" ]
            |> self.endsWith [
              "a"
              "b"
            ]
          )
          &&
            (
              [
                "a"
                "b"
                "c"
              ]
              |> self.stripEnd [
                "b"
                "c"
              ]
            ) == std.Option.Some [ "a" ]
          &&
            (
              [
                "a"
                "b"
                "c"
              ]
              |> self.stripEnd' [
                "b"
                "c"
              ]
            ) == [ "a" ]
          &&
            (
              [ "a" ]
              |> self.stripEnd [
                "a"
                "b"
              ]
            ) == std.Option.None
          |> std.test.ok;
        stripStartBangThrows =
          [ "a" ]
          |> self.stripStart' [
            "a"
            "b"
          ]
          |> std.test.throws;
        stripEndBangThrows =
          [ "a" ]
          |> self.stripEnd' [
            "a"
            "b"
          ]
          |> std.test.throws;
      };
      displayAndParse =
        (self.root |> self.display) == "$"
        &&
          (
            [
              "a"
              "b"
            ]
            |> self.display
          ) == "$.a.b"
        && ("$" |> self.parse) == std.Option.Some self.root
        &&
          ("$.a.b" |> self.parse) == std.Option.Some [
            "a"
            "b"
          ]
        && ("" |> self.parse) == std.Option.None
        && ("$." |> self.parse) == std.Option.None
        && ("$.a..b" |> self.parse) == std.Option.None
        && ("$a" |> self.parse) == std.Option.None
        && ("a.b" |> self.parse) == std.Option.None
        |> std.test.ok;
      parseBangThrowsOnInvalid = "a.b" |> self.parse' |> std.test.throws;
      ofObject =
        (self |> self.of) == std.Option.Some [
          "std"
          "Path"
        ]
        && (42 |> self.of) == std.Option.None
        |> std.test.ok;
      ofBangRejectsNonObject = 42 |> self.of' |> std.test.throws;
    };
  }
  <| {
    contract- = std.Contract.Named "std.Path" (std.List std.String);
    reducible- = std.Reducible;
    orderable- = std.Orderable;
    codec- = std.Codec;
    displayable- = std.Displayable;
    describable- = std.Describable;

    root = std.document "The empty root path (`[ ]`, rendered as `$`)." std.List.empty;
    empty = self.root;
    combine = std.List.combine;
    append = self.combine;

    isRoot = std.document "Returns whether `path` is the root path (`[ ]`)." std.List.isEmpty;

    child =
      std.document "Appends a single child `segment` onto `path` (`path |> std.Path.child segment`)."
        (segment: self.combine [ segment ]);

    parent = std.document "Returns the parent path (`Option Path`, `None` for root)." std.List.init;
    parent' = std.document "Returns the parent path, throwing on root." (
      path: path |> self.parent |> std.Option.expect' "std.Path.parent': root path has no parent"
    );

    leaf = std.document "Returns the final segment (`Option String`, `None` for root)." std.List.last;
    leaf' = std.document "Returns the final segment, throwing on root." (
      path: path |> self.leaf |> std.Option.expect' "std.Path.leaf': root path has no leaf"
    );

    startsWith =
      std.document "Returns whether `path` begins with `prefix` (`path |> std.Path.startsWith prefix`)."
        std.List.startsWith;

    stripStart =
      std.document
        "Strips leading `prefix` from `path` as `Option Path` (`path |> std.Path.stripStart prefix`)."
        std.List.stripStart;

    stripStart' =
      std.document "Strips leading `prefix` from `path`, throwing if absent."
        (
          prefix: path:
          path
          |> self.stripStart prefix
          |> std.Option.expect' "std.Path.stripStart': path '${self.display path}' does not start with '${self.display prefix}'"
        );

    endsWith =
      std.document "Returns whether `path` ends with `suffix` (`path |> std.Path.endsWith suffix`)."
        std.List.endsWith;

    stripEnd =
      std.document
        "Strips trailing `suffix` from `path` as `Option Path` (`path |> std.Path.stripEnd suffix`)."
        std.List.stripEnd;

    stripEnd' =
      std.document "Strips trailing `suffix` from `path`, throwing if absent."
        (
          suffix: path:
          path
          |> self.stripEnd suffix
          |> std.Option.expect' "std.Path.stripEnd': path '${self.display path}' does not end with '${self.display suffix}'"
        );

    compare =
      other: value:
      value
      |> std.List.zipWith (left: right: left |> std.String.compare right) other
      |> std.List.find (std.cmp.ne std.Ordering.Equal)
      |> std.Option.unwrapOr (std.List.length value |> std.Integer.compare (std.List.length other));

    of =
      std.document "Returns the root-relative path (`Option Path`) of an object (`None` for non-objects)."
        std.kernel.pathOf;
    of' =
      std.document "Returns the root-relative path (`Path`) of an object, throwing on non-objects."
        (value: value |> self.of |> std.Option.expect' "std.Path.of': expected an object");

    display = std.document "Formats `path` using the `$` root sigil (`$` or `$.a.b`)." (
      path: [ "$" ] ++ path |> std.String.join "."
    );
    describe = self.display;

    parse =
      std.document "Parses a `$`-rooted dot-separated path string (`$` or `$.a.b`) into `Option Path`."
        (
          text:
          text == "$"
          |> std.Bool.branch (std.Option.Some self.root) (
            text
            |> std.String.stripStart "$."
            |> std.Option.map (std.String.split ".")
            |> std.Option.filter (segments: !(segments |> std.List.any std.String.isEmpty))
          )
        );

    parse' = std.document "Parses a `$`-rooted path string, throwing on invalid syntax." (
      text: text |> self.parse |> std.Option.expect' "std.Path.parse': invalid path '${text}'"
    );

    encode = self.display;
    decode' = self.parse';
  }
)
