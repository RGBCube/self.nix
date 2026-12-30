{ std, ... }:
{
  std.Attrs = std.object (
    { self, std, ... }:
    {
      empty = std.atom { };
      isEmpty = std.cmp.eq self.empty;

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
        |> self.fromEntries;

      entries = attrs: attrs |> self.mapWithKey (name: value: { inherit name value; }) |> self.values;

      containsKey = key: attrs: attrs ? ${key};
      get = key: attrs: (attrs |> self.containsKey key) |> std.Bool.thenSome attrs.${key};
    }
  );
}
