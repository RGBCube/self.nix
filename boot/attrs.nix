{ std, ... }:
{
  std.Attrs =
    std.Value.Parameterized (A: A std.Any) (type: std.Value.Record { rest = std.Option.Some type; })
    // {
      empty = std.atom { };
      isEmpty = std.cmp.eq std.Attrs.empty;

      keys = builtins.attrNames;
      values = builtins.attrValues;
      fromEntries = builtins.listToAttrs;
      map = builtins.mapAttrs;

      fromKeys =
        f: keys:
        keys
        |> std.List.map (name: {
          inherit name;
          value = f name;
        })
        |> std.Attrs.fromEntries;

      entries = attrs: attrs |> std.Attrs.map (name: value: { inherit name value; }) |> std.Attrs.values;

      containsKey = key: attrs: attrs ? ${key};
      get = key: attrs: (attrs |> std.Attrs.containsKey key) |> std.Bool.thenSome attrs.${key};
    };
}
