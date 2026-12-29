{ std, ... }:
{
  std.Attrs =
    std.doc ''
      Attribute set type (callable as `std.Attrs V`) and pipe-last attrs operations.
    ''
    <| (
      std.trivial.functor (
        type:
        let
          type' = std.Type.from type;
        in
        std.Type "std.Attrs<${std.Type.describe type'}>" (
          value:
          (value |> std.Type.memberOf std.Attrs)
          && (std.kernel.keysOf value |> std.List.all (name: value.${name} |> std.Type.memberOf type'))
        )
      )
      // std.Type "std.Attrs" (
        value: builtins.isAttrs value && !(value |> std.Attrs.containsKey "__type__")
      )
      // {
        empty = std.boundary { };
        isEmpty = std.cmp.eq std.Attrs.empty;
        length = attrs: attrs |> std.Attrs.keys |> std.List.length;

        keys = builtins.attrNames;
        values = builtins.attrValues;
        fromEntries = builtins.listToAttrs;
        map = builtins.mapAttrs;
        remove = key: attrs: builtins.removeAttrs attrs [ key ];
        removeMany = keys: attrs: builtins.removeAttrs attrs keys;

        fromKeys =
          f: keys:
          keys
          |> std.List.map (name: {
            inherit name;
            value = f name;
          })
          |> std.Attrs.fromEntries;

        isDerivation = attrs: attrs |> std.Attrs.get "type" |> std.Option.any (std.cmp.eq "derivation");

        entries = attrs: attrs |> std.Attrs.map (name: value: { inherit name value; }) |> std.Attrs.values;

        containsKey = key: attrs: attrs ? ${key};
        containsValue = value: attrs: attrs |> std.Attrs.values |> std.List.contains value;
        get = key: attrs: (attrs |> std.Attrs.containsKey key) |> std.Bool.thenSome attrs.${key};
        get' =
          key: attrs: attrs |> std.Attrs.get key |> std.Option.expect' "Attrs.get': missing key '${key}'";

        filter =
          pred: attrs:
          attrs
          |> std.Attrs.removeMany (
            attrs |> std.Attrs.keys |> std.List.filter (name: !pred name attrs.${name})
          );

        filterMap =
          f: attrs:
          attrs
          |> std.Attrs.entries
          |> std.List.filterMap (
            { name, value }:
            f name value
            |> std.Option.map (mapped: {
              inherit name;
              value = mapped;
            })
          )
          |> std.Attrs.fromEntries;

        select =
          keys: attrs: attrs |> std.Attrs.intersect (keys |> std.Attrs.fromKeys (std.trivial.const null));

        merge = overrides: base: base // overrides;
        mergeAll =
          xs:
          let
            binaryMerge =
              start: end:
              if end - start == 1 then
                builtins.elemAt xs start
              else
                let
                  mid = builtins.div (start + end) 2;
                in
                binaryMerge start mid // binaryMerge mid end;
          in
          if std.List.isEmpty xs then std.Attrs.empty else binaryMerge 0 (std.List.length xs);
        intersect = mask: attrs: builtins.intersectAttrs mask attrs;
        zipWith = builtins.zipAttrsWith;

        upsert =
          key: value: attrs:
          attrs // { ${key} = value; };

        default =
          key: value: attrs:
          if attrs |> std.Attrs.containsKey key then attrs else attrs // { ${key} = value; };

        update =
          key: f: attrs:
          if attrs |> std.Attrs.containsKey key then attrs // { ${key} = f attrs.${key}; } else attrs;

        update' =
          key: f: attrs:
          if attrs |> std.Attrs.containsKey key then
            attrs // { ${key} = f attrs.${key}; }
          else
            throw "Attrs.update': missing key '${key}'";

        rename =
          old: new: attrs:
          if attrs |> std.Attrs.containsKey old then
            (attrs |> std.Attrs.remove old) // { ${new} = attrs.${old}; }
          else
            attrs;

        getPath =
          path: attrs:
          path
          |> std.List.fold (std.Option.Some attrs) (acc: key: acc |> std.Option.flatMap (std.Attrs.get key));

        getPath' =
          path: attrs:
          attrs
          |> std.Attrs.getPath path
          |> std.Option.expect' "Attrs.getPath': missing path '${path |> std.String.join "."}'";

        containsPath = path: attrs: attrs |> std.Attrs.getPath path |> std.Type.memberOf std.Option.Some;

        setPath =
          std.doc "Sets `value` at nested `path` inside `attrs`, creating intermediate attrsets as needed."
            (
              path: value: attrs:
              let
                len = std.List.length path;
                go =
                  i: cur:
                  if i == len then
                    value
                  else
                    let
                      k = builtins.elemAt path i;
                      base = if cur |> std.Type.memberOf std.Attrs then cur else std.Attrs.empty;
                      child = base |> std.Attrs.get k |> std.Option.unwrapOr std.Attrs.empty;
                    in
                    base // { ${k} = go (i + 1) child; };
              in
              go 0 attrs
            );

        fromPath =
          std.doc
            "Builds a nested attrset placing `value` at `path` (e.g. `fromPath [ \"a\" \"b\" ] 1 == { a.b = 1; }`)."
            (path: value: std.Attrs.empty |> std.Attrs.setPath path value);

        mapEntries =
          f: attrs:
          attrs
          |> std.Attrs.map f
          |> std.Attrs.values
          |> std.Attrs.fromEntries;
      }
    );

  std.boundary.implicit.derivation = std.Attrs.isDerivation;
}
