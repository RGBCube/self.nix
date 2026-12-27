{ std, ... }:
let
  lowerChars = std.String.chars "abcdefghijklmnopqrstuvwxyz";
  upperChars = std.String.chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ";
  escapeRegex =
    let
      special = std.String.chars "\\[{()^$?*+|.";
    in
    std.String.replaceMany special (special |> std.List.map (c: "\\${c}"));
  trimMatch =
    pattern: s:
    s
    |> std.String.match pattern
    |> std.Option.mapOr "" builtins.head
    |> std.String.addContextFrom s;
in
{
  std.String =
    std.doc ''
      String type and pipe-last string operations.
    ''
    <| (
      std.Type "std.String" builtins.isString
      // {
        empty = "";
        isEmpty = std.cmp.eq std.String.empty;

        join = builtins.concatStringsSep;
        length = builtins.stringLength;

        slice =
          start: end: s:
          let
            lo = start |> std.Int.max 0;
            len = end - lo;
          in
          builtins.substring lo (if len > 0 then len else 0) s;

        startsWith = prefix: s: builtins.substring 0 (std.String.length prefix) s == prefix;

        endsWith =
          suffix: s:
          let
            lenS = std.String.length s;
            lenSuffix = std.String.length suffix;
          in
          lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix;

        stripStart =
          prefix: s:
          (s |> std.String.startsWith prefix)
          |> std.Bool.thenSome (builtins.substring (std.String.length prefix) (-1) s);
        stripStart' =
          prefix: s:
          s
          |> std.String.stripStart prefix
          |> std.Option.expect' "String.stripStart': missing prefix '${prefix}'";

        stripEnd =
          suffix: s:
          let
            lenS = std.String.length s;
            lenSuffix = std.String.length suffix;
          in
          (lenS >= lenSuffix && builtins.substring (lenS - lenSuffix) lenSuffix s == suffix)
          |> std.Bool.thenSome (builtins.substring 0 (lenS - lenSuffix) s);
        stripEnd' =
          suffix: s:
          s
          |> std.String.stripEnd suffix
          |> std.Option.expect' "String.stripEnd': missing suffix '${suffix}'";

        replace = from: to: builtins.replaceStrings [ from ] [ to ];
        replaceMany = builtins.replaceStrings;
        toUpper = std.String.replaceMany lowerChars upperChars;
        toLower = std.String.replaceMany upperChars lowerChars;

        chars = s: std.List.generate (i: builtins.substring i 1 s) (std.String.length s);

        contains = sub: s: std.String.isEmpty sub || (s |> std.String.replace sub "") != s;

        match =
          std.doc
            "Matches an entire string against a POSIX extended regex, returning `Option<[String | null]>`."
            (pattern: s: builtins.match pattern s |> std.Option.fromNullable);

        split =
          sep: s:
          if std.String.isEmpty sep then
            std.String.chars s
          else
            builtins.split (escapeRegex sep) s
            |> std.List.filter (std.Type.memberOf std.String)
            |> std.List.map (std.String.addContextFrom s);

        lines =
          std.doc
            "Splits `s` into lines on `\\n` or `\\r\\n` (matching Rust's `str::lines`: ignores a single trailing newline, preserves bare `\\r`)."
            (
              s:
              if std.String.isEmpty s then
                std.List.empty
              else
                let
                  trimmed =
                    s
                    |> std.String.stripEnd "\r\n"
                    |> std.Option.or (s |> std.String.stripEnd "\n")
                    |> std.Option.unwrapOr s;
                in
                builtins.split "\r?\n" trimmed
                |> std.List.filter (std.Type.memberOf std.String)
                |> std.List.map (std.String.addContextFrom s)
            );

        words =
          s:
          builtins.split "[ \t\n\r]+" s
          |> std.List.filter (x: (x |> std.Type.memberOf std.String) && !std.String.isEmpty x)
          |> std.List.map (std.String.addContextFrom s);

        trimStart = trimMatch "[ \t\r\n]*(.*)";
        trimEnd = trimMatch "(.*[^ \t\r\n])[ \t\r\n]*";
        trim = trimMatch "[ \t\r\n]*(.*[^ \t\r\n])[ \t\r\n]*";

        trimStartMatches = std.doc "Repeatedly strips literal substring `pat` from the start of `s`." (
          pat: s:
          let
            lenS = std.String.length s;
            lenP = std.String.length pat;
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
            lenP = std.String.length pat;
            go =
              end:
              if end >= lenP && builtins.substring (end - lenP) lenP s == pat then
                go (end - lenP)
              else
                builtins.substring 0 end s;
          in
          if lenP == 0 then s else go (std.String.length s)
        );

        trimMatches = std.doc "Repeatedly strips literal substring `pat` from both ends of `s`." (
          pat: s: s |> std.String.trimStartMatches pat |> std.String.trimEndMatches pat
        );

        trimStartAny = std.doc "Repeatedly strips any substring in list `pats` from the start of `s`." (
          pats: s:
          let
            nonEmpty =
              pats
              |> std.Type.check' (std.List std.String)
              |> std.List.filter (p: !std.String.isEmpty p)
              |> std.List.map (p: {
                inherit p;
                len = std.String.length p;
              });
            lenS = std.String.length s;
            go =
              start:
              nonEmpty
              |> std.List.find ({ p, len }: start + len <= lenS && builtins.substring start len s == p)
              |> std.Option.match {
                Some = { len, ... }: go (start + len);
                None = std.trivial.const (builtins.substring start (-1) s);
              };
          in
          if std.List.isEmpty nonEmpty then s else go 0
        );

        trimEndAny = std.doc "Repeatedly strips any substring in list `pats` from the end of `s`." (
          pats: s:
          let
            nonEmpty =
              pats
              |> std.Type.check' (std.List std.String)
              |> std.List.filter (p: !std.String.isEmpty p)
              |> std.List.map (p: {
                inherit p;
                len = std.String.length p;
              });
            go =
              end:
              nonEmpty
              |> std.List.find ({ p, len }: end >= len && builtins.substring (end - len) len s == p)
              |> std.Option.match {
                Some = { len, ... }: go (end - len);
                None = std.trivial.const (builtins.substring 0 end s);
              };
          in
          if std.List.isEmpty nonEmpty then s else go (std.String.length s)
        );

        trimAny = std.doc "Repeatedly strips any substring in list `pats` from both ends of `s`." (
          pats: s: s |> std.String.trimStartAny pats |> std.String.trimEndAny pats
        );

        trimStartBy = std.doc "Repeatedly strips leading 1-char strings matching `pred` from `s`." (
          pred: s:
          let
            lenS = std.String.length s;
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
          go (std.String.length s)
        );

        trimBy = std.doc "Repeatedly strips 1-char strings matching `pred` from both ends of `s`." (
          pred: s: s |> std.String.trimStartBy pred |> std.String.trimEndBy pred
        );

        repeat = n: s: std.List.repeat n s |> std.String.join "";

        addContextFrom =
          std.doc "Copies Nix string context from `src` onto `s` (`s |> String.addContextFrom src`)."
            (src: s: builtins.substring 0 0 src + s);
        hasContext = std.doc "Returns whether `s` carries Nix store string context." builtins.hasContext;
        getContext = std.doc "Returns the Nix string context attrset of `s`." builtins.getContext;
        discardContext = std.doc "Strips all Nix string context from `s` (`builtins.unsafeDiscardStringContext`)." builtins.unsafeDiscardStringContext;
      }
    );
}
