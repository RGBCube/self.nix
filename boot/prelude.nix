# Private pure-Nix prelude for the Stage-0 Self 3.0 kernel (`boot/`).
# Uses only Nix `builtins` — never exposed on `std`, keeping `boot/kernel.nix`
# readable and completely isolated from Stage-1 / user forks of `std.*`.
let
  fix =
    f:
    let
      fixed = f fixed;
    in
    fixed;
in
fix (prelude: {
  inherit fix;
  id = x: x;
  const = x: _: x;

  Option = {
    None = {
      __tag__ = "boot.Option.None";
    };
    Some = value: {
      __tag__ = "boot.Option.Some";
      __value__ = value;
    };
    isSome = option: (option ? __tag__) && option.__tag__ == "boot.Option.Some";
    expect' = message: option: if prelude.Option.isSome option then option.__value__ else throw message;
    unwrap' = prelude.Option.expect' "boot.Option.unwrap': called on None";
    unwrapOr = default: option: if prelude.Option.isSome option then option.__value__ else default;
    map =
      f: option:
      if prelude.Option.isSome option then
        prelude.Option.Some (f option.__value__)
      else
        prelude.Option.None;
    mapOr =
      default: f: option:
      if prelude.Option.isSome option then f option.__value__ else default;
    flatMap =
      f: option: if prelude.Option.isSome option then f option.__value__ else prelude.Option.None;
    toList = option: if prelude.Option.isSome option then [ option.__value__ ] else [ ];
  };

  Boolean = {
    thenSome = value: cond: if cond then prelude.Option.Some value else prelude.Option.None;
  };

  List = {
    empty = [ ];
    isEmpty = xs: xs == [ ];
    length = builtins.length;
    head' = builtins.head;
    tail' = builtins.tail;
    map = builtins.map;
    filter = builtins.filter;
    flatMap = builtins.concatMap;
    flatten = builtins.concatLists;
    any = builtins.any;
    all = builtins.all;
    contains = builtins.elem;
    fold =
      init: f: xs:
      builtins.seq init (builtins.foldl' f init xs);
    filterMap = f: prelude.List.flatMap (x: f x |> prelude.Option.toList);
    partition =
      pred: xs:
      let
        split = builtins.partition pred xs;
      in
      {
        matched = split.right;
        rest = split.wrong;
      };
    unique = prelude.List.fold [ ] (acc: x: if prelude.List.contains x acc then acc else acc ++ [ x ]);
    minBy =
      lt: xs:
      if prelude.List.isEmpty xs then
        prelude.Option.None
      else
        prelude.Option.Some (
          prelude.List.tail' xs
          |> prelude.List.fold (prelude.List.head' xs) (best: x: if lt x best then x else best)
        );
    min = prelude.List.minBy (a: b: a < b);
    take = count: xs: builtins.genList (index: builtins.elemAt xs index) count;
    findIndex =
      pred: xs:
      let
        length = prelude.List.length xs;
        go =
          index:
          if index >= length then
            prelude.Option.None
          else if pred (builtins.elemAt xs index) then
            prelude.Option.Some index
          else
            go (index + 1);
      in
      go 0;
  };

  Attrs = {
    empty = { };
    isEmpty = attrs: attrs == { };
    keys = builtins.attrNames;
    values = builtins.attrValues;
    fromEntries = builtins.listToAttrs;
    map = f: builtins.mapAttrs (_: f);
    containsKey = key: attrs: attrs ? ${key};
    get = key: attrs: (attrs ? ${key}) |> prelude.Boolean.thenSome attrs.${key};
    fromKeys =
      f: keys:
      keys
      |> prelude.List.map (name: {
        inherit name;
        value = f name;
      })
      |> prelude.Attrs.fromEntries;
    entries =
      attrs:
      attrs |> builtins.mapAttrs (name: value: { inherit name value; }) |> prelude.Attrs.values;
  };

  String = {
    join = builtins.concatStringsSep;
    length = builtins.stringLength;
    startsWith = prefix: s: builtins.substring 0 (prelude.String.length prefix) s == prefix;
    endsWith =
      suffix: s:
      let
        textLength = prelude.String.length s;
        suffixLength = prelude.String.length suffix;
      in
      textLength >= suffixLength
      && builtins.substring (textLength - suffixLength) suffixLength s == suffix;
    stripEnd =
      suffix: s:
      let
        textLength = prelude.String.length s;
        suffixLength = prelude.String.length suffix;
      in
      (
        textLength >= suffixLength
        && builtins.substring (textLength - suffixLength) suffixLength s == suffix
      )
      |> prelude.Boolean.thenSome (builtins.substring 0 (textLength - suffixLength) s);
    splitDot = s: builtins.split "\\." s |> prelude.List.filter builtins.isString;
  };
})
