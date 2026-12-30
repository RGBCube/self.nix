# Stage-0 `{ std, org }` prelude — a strict, pure-Nix subset of Stage-1 `std` + `org.nixos.nix`.
# Shares the exact same API and wire tags (`std.Option.{Some,None}`), keeping `boot/` files
# written as normal `{ std, org }:` modules while isolating the kernel from user overrides.
(
  fn:
  let
    fixed = fn fixed;
  in
  fixed
)
  (
    root:
    let
      inherit (root) std org;
    in
    {
      org.nixos.nix.eval.try =
        value:
        let
          result = builtins.tryEval value;
        in
        result.success |> std.Bool.thenSome result.value;

      std = {
        Function = {
          fix =
            fn:
            let
              fixed = fn fixed;
            in
            fixed;
          id = value: value;
          const = value: _: value;
        };
        callable = fn: { __functor = _: fn; };
        throwIf =
          cond: message: value:
          cond |> std.Bool.branch (throw message) value;

        Bool = {
          branch =
            consequence: alternative: cond:
            if cond then consequence else alternative;
          thenSome = value: std.Bool.branch (std.Option.Some value) std.Option.None;
          thenAttrs = attrs: std.Bool.branch attrs { };
        };

        Option = {
          None = {
            __tag = "std.Option.None";
          };
          Some = value: {
            __tag = "std.Option.Some";
            __value = value;
          };
          mapOr =
            default: fn: option:
            ((option ? __tag) && option.__tag == "std.Option.Some")
            |> std.Bool.branch (fn option.__value) default;
          expect' = message: std.Option.mapOr (throw message) std.Function.id;
          unwrap' = std.Option.expect' "std.Option.unwrap': called on None";
          unwrapOr = default: std.Option.mapOr default std.Function.id;
          map = fn: std.Option.mapOr std.Option.None (value: std.Option.Some (fn value));
          flatMap = fn: std.Option.mapOr std.Option.None fn;
          filter = pred: std.Option.flatMap (value: pred value |> std.Bool.thenSome value);
          toList = std.Option.mapOr [ ] (value: [ value ]);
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
          filterMap = fn: std.List.flatMap (item: fn item |> std.Option.toList);
          partition =
            pred: list:
            let
              split = builtins.partition pred list;
            in
            {
              matched = split.right;
              rest = split.wrong;
            };
          unique = std.List.fold [ ] (acc: item: if std.List.contains item acc then acc else acc ++ [ item ]);
          minBy =
            lt: list:
            if std.List.isEmpty list then
              std.Option.None
            else
              std.Option.Some (
                std.List.tail' list
                |> std.List.fold (std.List.head' list) (best: item: if lt item best then item else best)
              );
          min = std.List.minBy (left: right: left < right);
          take = count: list: builtins.genList (index: builtins.elemAt list index) count;
          enumerate =
            list:
            builtins.genList (index: {
              inherit index;
              value = builtins.elemAt list index;
            }) (std.List.length list);
          find =
            pred: list:
            let
              length = std.List.length list;
              step =
                index:
                if index >= length then
                  std.Option.None
                else
                  let
                    item = builtins.elemAt list index;
                  in
                  if pred item then std.Option.Some item else step (index + 1);
            in
            step 0;
        };

        Attrs = {
          keys = builtins.attrNames;
          values = builtins.attrValues;
          fromEntries = builtins.listToAttrs;
          map = fn: builtins.mapAttrs (_: fn);
          imap = builtins.mapAttrs;
          containsKey = key: attrs: attrs ? ${key};
          get = key: attrs: (attrs ? ${key}) |> std.Bool.thenSome attrs.${key};
          fromKeys =
            fn: keys:
            keys
            |> std.List.map (name: {
              inherit name;
              value = fn name;
            })
            |> std.Attrs.fromEntries;
          entries =
            attrs: attrs |> builtins.mapAttrs (name: value: { inherit name value; }) |> std.Attrs.values;
        };

        String = {
          join = builtins.concatStringsSep;
          length = builtins.stringLength;
          startsWith = prefix: text: builtins.substring 0 (std.String.length prefix) text == prefix;
          endsWith =
            suffix: text:
            let
              textLength = std.String.length text;
              suffixLength = std.String.length suffix;
            in
            textLength >= suffixLength
            && builtins.substring (textLength - suffixLength) suffixLength text == suffix;
          stripEnd =
            suffix: text:
            let
              textLength = std.String.length text;
              suffixLength = std.String.length suffix;
            in
            (
              textLength >= suffixLength
              && builtins.substring (textLength - suffixLength) suffixLength text == suffix
            )
            |> std.Bool.thenSome (builtins.substring 0 (textLength - suffixLength) text);
          split =
            let
              special = [
                "\\"
                "["
                "{"
                "("
                ")"
                "^"
                "$"
                "?"
                "*"
                "+"
                "|"
                "."
              ];
              chars =
                text: builtins.genList (index: builtins.substring index 1 text) (builtins.stringLength text);
              escapeRegex =
                text:
                chars text
                |> std.List.map (char: if std.List.contains char special then "\\${char}" else char)
                |> std.String.join "";
            in
            separator: text:
            (separator == "")
            |> std.Bool.branch (chars text) (
              builtins.split (escapeRegex separator) text |> std.List.filter builtins.isString
            );
        };

        Seal = std.callable (
          {
            label ? "sealed",
            error ? "std.Seal: invalid key",
          }:
          let
            challenge = {
              _ = _: label;
            };
            response = {
              _ = _: error;
            };
          in
          root.std.Function.fix (self: {
            seal =
              payload:
              {
                ${label} =
                  candidate:
                  (candidate == challenge)
                  |> std.Bool.branch {
                    inherit response payload;
                  } (throw error);
              }
              |> std.Attrs.values
              |> std.List.head';
            unseal =
              box:
              builtins.isFunction box
              |> std.Bool.branch (
                org.nixos.nix.eval.try (box challenge)
                |> std.Option.filter (
                  result: builtins.isAttrs result && (result ? response) && result.response == response
                )
                |> std.Option.map ({ payload, ... }: payload)
              ) std.Option.None;
            unseal' = message: box: self.unseal box |> std.Option.expect' message;
            unsealAttr = key: value: value |> std.Attrs.get key |> std.Option.flatMap self.unseal;
            isSealed = box: self.unseal box |> std.Option.mapOr false (std.Function.const true);
          })
        );
      };
    }
  )
