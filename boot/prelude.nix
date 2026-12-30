# Private pure-Nix prelude for the Stage-0 Self 3.0 kernel (`boot/`).
# Uses only Nix `builtins` — never exposed on `std`, keeping `boot/kernel.nix`
# readable and completely isolated from Stage-1 / user forks of `std.*`.
let
  fix =
    fn:
    let
      fixed = fn fixed;
    in
    fixed;
in
fix (prelude: {
  inherit fix;
  id = value: value;
  const = value: _: value;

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
      fn: option:
      if prelude.Option.isSome option then
        prelude.Option.Some (fn option.__value__)
      else
        prelude.Option.None;
    mapOr =
      default: fn: option:
      if prelude.Option.isSome option then fn option.__value__ else default;
    flatMap =
      fn: option: if prelude.Option.isSome option then fn option.__value__ else prelude.Option.None;
    toList = option: if prelude.Option.isSome option then [ option.__value__ ] else [ ];
  };

  Bool = {
    thenSome = value: cond: if cond then prelude.Option.Some value else prelude.Option.None;
  };

  List = {
    empty = [ ];
    isEmpty = list: list == [ ];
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
      init: fn: list:
      builtins.seq init (builtins.foldl' fn init list);
    filterMap = fn: prelude.List.flatMap (item: fn item |> prelude.Option.toList);
    partition =
      pred: list:
      let
        split = builtins.partition pred list;
      in
      {
        matched = split.right;
        rest = split.wrong;
      };
    unique = prelude.List.fold [ ] (
      acc: item: if prelude.List.contains item acc then acc else acc ++ [ item ]
    );
    minBy =
      lt: list:
      if prelude.List.isEmpty list then
        prelude.Option.None
      else
        prelude.Option.Some (
          prelude.List.tail' list
          |> prelude.List.fold (prelude.List.head' list) (best: item: if lt item best then item else best)
        );
    min = prelude.List.minBy (left: right: left < right);
    take = count: list: builtins.genList (index: builtins.elemAt list index) count;
    findIndex =
      pred: list:
      let
        length = prelude.List.length list;
        step =
          index:
          if index >= length then
            prelude.Option.None
          else if pred (builtins.elemAt list index) then
            prelude.Option.Some index
          else
            step (index + 1);
      in
      step 0;
  };

  Attrs = {
    empty = { };
    isEmpty = attrs: attrs == { };
    keys = builtins.attrNames;
    values = builtins.attrValues;
    fromEntries = builtins.listToAttrs;
    map = fn: builtins.mapAttrs (_: fn);
    containsKey = key: attrs: attrs ? ${key};
    get = key: attrs: (attrs ? ${key}) |> prelude.Bool.thenSome attrs.${key};
    fromKeys =
      fn: keys:
      keys
      |> prelude.List.map (name: {
        inherit name;
        value = fn name;
      })
      |> prelude.Attrs.fromEntries;
    entries =
      attrs: attrs |> builtins.mapAttrs (name: value: { inherit name value; }) |> prelude.Attrs.values;
  };

  String = {
    join = builtins.concatStringsSep;
    length = builtins.stringLength;
    startsWith = prefix: text: builtins.substring 0 (prelude.String.length prefix) text == prefix;
    endsWith =
      suffix: text:
      let
        textLength = prelude.String.length text;
        suffixLength = prelude.String.length suffix;
      in
      textLength >= suffixLength
      && builtins.substring (textLength - suffixLength) suffixLength text == suffix;
    stripEnd =
      suffix: text:
      let
        textLength = prelude.String.length text;
        suffixLength = prelude.String.length suffix;
      in
      (
        textLength >= suffixLength
        && builtins.substring (textLength - suffixLength) suffixLength text == suffix
      )
      |> prelude.Bool.thenSome (builtins.substring 0 (textLength - suffixLength) text);
    splitDot = text: builtins.split "\\." text |> prelude.List.filter builtins.isString;
  };
})
