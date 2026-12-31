{ std }:
std.document ''
  Root-relative slot/object path (`List String`, rendered as `$` / `$.a.b`), implementing `Reducible`, `Orderable`, and `Codec`.
''
<| std.define (
  self:
  std.test.suite {
    reducible- = std.test.spec.of' std.Reducible;
    orderable- = std.test.spec.of' std.Orderable;
    codec- = std.test.spec.of' std.Codec;
    displayable- = std.test.spec.of' std.Displayable;
    describable- = std.test.spec.of' std.Describable;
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
      parentAndLeafBangThrowOnRoot =
        (std.test.throws (self.root |> self.parent') == std.test.Outcome.Pass)
        && (std.test.throws (self.root |> self.leaf') == std.test.Outcome.Pass)
        |> std.test.ok;
      startsWithAndStripStart =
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
            [ "a" ]
            |> self.stripStart [
              "a"
              "b"
            ]
          ) == std.Option.None
        |> std.test.ok;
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
      parseBangThrowsOnInvalid = std.test.throws ("a.b" |> self.parse');
      ofObject =
        (self |> self.of) == std.Option.Some [
          "std"
          "Path"
        ]
        && (42 |> self.of) == std.Option.None
        |> std.test.ok;
      ofBangRejectsNonObject = std.test.throws (42 |> self.of');
    };
  }
  <| {
    value- = std.Value.Named "std.Path" (std.List std.String);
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
        (prefix: path: (path |> std.List.take (std.List.length prefix)) == prefix);

    stripStart =
      std.document
        "Strips leading `prefix` from `path` as `Option Path` (`path |> std.Path.stripStart prefix`)."
        (
          prefix: path:
          path |> self.startsWith prefix |> std.Bool.thenSome (path |> std.List.drop (std.List.length prefix))
        );

    compare =
      other: value:
      value
      |> std.List.zipWith (left: right: left |> std.String.compare right) other
      |> std.List.find (std.cmp.ne std.Ordering.Equal)
      |> std.Option.unwrapOr (std.List.length value |> std.Integer.compare (std.List.length other));

    of =
      std.document "Returns the root-relative path (`Option Path`) of an object (`None` for non-objects)."
        (value: value |> std.metadata.of |> std.Option.map (metadata: metadata.std.object.path));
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
