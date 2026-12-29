{ std, ... }:
{
  std.Attrs =
    std.Value.Parameterized (A: A std.Any) (type: std.Value.Record { rest = std.Option.Some type; })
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

      append = overrides: base: base // overrides;
      intersect = mask: attrs: builtins.intersectAttrs mask attrs;
    };

  std.boundary.implicit.derivation = std.Attrs.isDerivation;
}
