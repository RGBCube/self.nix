{ self, std, ... }:
std.document ''
  Attribute set type (`Reducible`, `Filterable`, `Traversable`, callable as `std.Attrs V`) and pipe-last attrs operations (`map`/`filter`/`filterMap` act on values; `*WithKey` pass keys).
''
<| std.test.suite {
  reducible- = (std.metadataOf std.Reducible).std.test.spec;
  filterable- = (std.metadataOf std.Filterable).std.test.spec;
  traversable- = (std.metadataOf std.IndexedTraversable).std.test.spec;
  target = self;
  values = [
    { }
    { a = 1; }
    {
      a = 2;
      b = 3;
    }
  ];
  f = x: x + 1;
  g = x: x * 2;
  pred = x: x > 1;

  cases = {
    setPath =
      ({ } |> self.setPath [ "a" "b" ] 42)
      |> std.test.eq {
        a.b = 42;
      };
    getPath =
      (
        {
          a.b = 42;
        }
        |> self.getPath [
          "a"
          "b"
        ]
      )
      |> std.test.eq (std.Option.Some 42);
    removePath =
      (
        {
          a = {
            b = 1;
            c = 2;
          };
        }
        |> self.removePath [
          "a"
          "b"
        ]
      )
      |> std.test.eq { a.c = 2; };
    selectAndOmit =
      let
        m = {
          a = 1;
          b = 2;
          c = 3;
        };
      in
      (
        (
          m
          |> self.select [
            "a"
            "c"
          ]
        ) == {
          a = 1;
          c = 3;
        }
        &&
          (m |> self.omit [ "b" ]) == {
            a = 1;
            c = 3;
          }
      )
      |> std.test.ok;
    mapKeys =
      (
        {
          a = 1;
          b = 2;
        }
        |> self.mapKeys (k: "k_${k}")
      )
      |> std.test.eq {
        k_a = 1;
        k_b = 2;
      };
    traverseValidation =
      let
        checkPos =
          x: if x > 0 then std.Validation.Valid x else std.Validation.Invalid [ "bad:${toString x}" ];
      in
      (
        {
          a = 1;
          b = -2;
          c = 0;
        }
        |> self.traverse std.Validation checkPos
      )
      |> std.test.eq (
        std.Validation.Invalid [
          "bad:-2"
          "bad:0"
        ]
      );
  };
}
<| (
  std.Value.Parameterized (Attrs: Attrs std.Any) (type: std.Value.Attrs { rest = type; })
  // {
    reducible- = std.Reducible;
    filterable- = std.Filterable;
    traversable- = std.IndexedTraversable;

    empty = std.atom { };
    keys = builtins.attrNames;
    values = builtins.attrValues;
    fromEntries = builtins.listToAttrs;
    mapWithKey = builtins.mapAttrs;
    mapWithIndex = self.mapWithKey;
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

    length = attrs: attrs |> self.keys |> std.List.length;
    isEmpty = attrs: self.length attrs |> std.Integer.eq 0;
    remove = key: self.omit [ key ];
    omit = std.document "Drops the listed `keys` from `attrs` (dual of `Attrs.select`)." (
      keys: attrs: builtins.removeAttrs attrs keys
    );
    containsValue = value: attrs: attrs |> self.values |> std.List.contains value;
    get' = key: attrs: attrs |> self.get key |> std.Option.expect' "Attrs.get': missing key '${key}'";

    filterWithKey =
      pred: attrs:
      attrs
      |> self.omit (
        attrs |> self.keys |> std.List.filter (name: pred name attrs.${name} |> std.Bool.not)
      );

    filterMapWithKey =
      f: attrs:
      attrs
      |> self.entries
      |> std.List.filterMap (
        { name, value }:
        f name value
        |> std.Option.map (mapped: {
          inherit name;
          value = mapped;
        })
      )
      |> self.fromEntries;

    filterMap = f: self.filterMapWithKey (_: f);

    fold =
      init: f: attrs:
      attrs |> self.values |> std.List.fold init f;

    traverseWithIndex =
      applicable: transform: attrs:
      attrs
      |> self.entries
      |> std.List.fold (applicable.pure self.empty) (
        accumulator:
        { name, value }:
        applicable.pure (record: item: record // { ${name} = item; })
        |> applicable.apply accumulator
        |> applicable.apply (transform name value)
      );

    combine = overrides: base: base // overrides;

    select =
      keys: attrs:
      keys
      |> std.List.filterMap (
        k:
        attrs
        |> self.get k
        |> std.Option.map (value: {
          name = k;
          inherit value;
        })
      )
      |> self.fromEntries;

    intersect = mask: self.select (mask |> self.keys);

    zipWith =
      f: listOfAttrs:
      listOfAttrs
      |> std.List.flatMap self.keys
      |> std.List.unique
      |> self.fromKeys (k: f k (listOfAttrs |> std.List.filterMap (self.get k)));

    upsert =
      key: value: attrs:
      attrs // { ${key} = value; };

    default = key: value: std.Function.applyIfNotBy (self.containsKey key) (self.upsert key value);

    update =
      key: f: attrs:
      attrs |> self.get key |> std.Option.mapOr attrs (v: attrs |> self.upsert key (f v));

    update' =
      key: f: attrs:
      attrs |> self.upsert key (f (attrs |> self.get' key));

    rename =
      old: new: attrs:
      attrs |> self.get old |> std.Option.mapOr attrs (v: attrs |> self.remove old |> self.upsert new v);

    getPath =
      path: attrs:
      path |> std.List.fold (std.Option.Some attrs) (acc: key: acc |> std.Option.flatMap (self.get key));

    getPath' =
      path: attrs:
      attrs
      |> self.getPath path
      |> std.Option.expect' "Attrs.getPath': missing path '${path |> std.String.join "."}'";

    containsPath =
      path: attrs: attrs |> self.getPath path |> std.Option.mapOr false (std.Function.const true);

    setPath =
      std.document
        "Sets `value` at nested `path` inside `attrs`, creating intermediate attrsets as needed."
        (
          path: value: attrs:
          std.Function.fix
            (
              go:
              { p, curr }:
              p
              |> std.List.head
              |> std.Option.match {
                None = std.Function.const value;
                Some =
                  k:
                  let
                    base = (curr |> std.Value.lte self) |> std.Bool.branch curr self.empty;
                    child = base |> self.get k |> std.Option.unwrapOr self.empty;
                  in
                  base
                  |> self.upsert k (go {
                    p = p |> std.List.tail';
                    curr = child;
                  });
              }
            )
            {
              p = path;
              curr = attrs;
            }
        );

    fromPath =
      std.document
        "Builds a nested attrset placing `value` at `path` (e.g. `fromPath [ \"a\" \"b\" ] 1 == { a.b = 1; }`)."
        (path: value: self.empty |> self.setPath path value);

    removePath =
      std.document
        "Removes the leaf attribute at nested `path` inside `attrs` if present (dual of `Attrs.setPath`)."
        (
          path: attrs:
          std.Function.fix
            (
              go:
              { p, curr }:
              (curr |> std.Value.lte self)
              |> std.Bool.branch (
                p
                |> std.List.head
                |> std.Option.match {
                  None = std.Function.const curr;
                  Some =
                    k:
                    let
                      rest = p |> std.List.tail';
                    in
                    curr
                    |> self.get k
                    |> std.Option.mapOr curr (
                      child:
                      std.List.isEmpty rest
                      |> std.Bool.branch (curr |> self.remove k) (
                        curr
                        |> self.upsert k (go {
                          p = rest;
                          curr = child;
                        })
                      )
                    );
                }
              ) curr
            )
            {
              p = path;
              curr = attrs;
            }
        );

    mapKeys = std.document "Maps a function over attrset keys (`attrs |> Attrs.mapKeys f`)." (
      f: attrs:
      attrs
      |> self.entries
      |> std.List.map (
        { name, value }: {
          name = f name;
          inherit value;
        }
      )
      |> self.fromEntries
    );

    mapEntries =
      f: attrs:
      attrs
      |> self.mapWithKey f
      |> self.values
      |> self.fromEntries;
  }
)
