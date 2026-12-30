{ std, ... }:
{
  std.Attrs = {
    empty = std.atom { };
    isEmpty = std.cmp.eq std.Attrs.empty;

    keys = builtins.attrNames;
    values = builtins.attrValues;
    fromEntries = builtins.listToAttrs;
    mapWithKey = builtins.mapAttrs;
    map = f: builtins.mapAttrs (_: f);

    fromKeys =
      f: keys:
      keys
      |> std.List.map (name: {
        inherit name;
        value = f name;
      })
      |> std.Attrs.fromEntries;

    entries = attrs: attrs |> std.Attrs.mapWithKey (name: value: { inherit name value; }) |> std.Attrs.values;

    containsKey = key: attrs: attrs ? ${key};
    get = key: attrs: (attrs |> std.Attrs.containsKey key) |> std.Bool.thenSome attrs.${key};
  };
}
