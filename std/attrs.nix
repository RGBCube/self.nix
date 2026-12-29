{ std, ... }:
{
  std.Attrs =
    std.doc ''
      Attribute set type (`Reducible`, callable as `std.Attrs V`, plus `Values` `Traversable`) and pipe-last attrs operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        reducible- = std.test.specOf std.Reducible;
        target = self;
        values = [
          { }
          { a = 1; }
          {
            a = 2;
            b = 3;
          }
        ];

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
            ((m |> self.select [ "a" "c" ]) == { a = 1; c = 3; } && (m |> self.omit [ "b" ]) == { a = 1; c = 3; })
            |> std.test.ok;
          mapKeys =
            ({ a = 1; b = 2; } |> self.mapKeys (k: "k_${k}"))
            |> std.test.eq {
              k_a = 1;
              k_b = 2;
            };
          traverseValidation =
            let
              V = std.Validation;
              checkPos = x: if x > 0 then V.Valid x else V.Invalid [ "bad:${toString x}" ];
            in
            (
              {
                a = 1;
                b = -2;
                c = 0;
              }
              |> self.Values.traverse V checkPos
            )
            |> std.test.eq (
              V.Invalid [
                "bad:-2"
                "bad:0"
              ]
            );
        };
      }
      <| (
        std.Value.Parameterized (A: A std.Any) (type: std.Value.Attrs { rest = type; })
        // {
          reducible- = std.Reducible;

        length = attrs: attrs |> self.keys |> std.List.length;
        remove = key: attrs: builtins.removeAttrs attrs [ key ];
        omit = std.doc "Drops the listed `keys` from `attrs` (dual of `Attrs.select`)." (
          keys: attrs: builtins.removeAttrs attrs keys
        );
        containsValue = value: attrs: attrs |> self.values |> std.List.contains value;
        get' = key: attrs: attrs |> self.get key |> std.Option.expect' "Attrs.get': missing key '${key}'";

        filter =
          pred: attrs:
          attrs |> self.omit (attrs |> self.keys |> std.List.filter (name: !pred name attrs.${name}));

        filterMap =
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

        append = overrides: base: base // overrides;
        intersect = mask: attrs: builtins.intersectAttrs mask attrs;

        select = keys: attrs: attrs |> self.intersect (keys |> self.fromKeys (std.Function.const std.Unit));

        concat =
          xs:
          let
            binaryMerge =
              start: end:
              if end - start == 1 then
                xs |> std.List.get' start
              else
                let
                  mid = (start + end) |> std.Int.div' 2;
                in
                binaryMerge start mid // binaryMerge mid end;
          in
          if std.List.isEmpty xs then self.empty else binaryMerge 0 (std.List.length xs);

        zipWith = builtins.zipAttrsWith;

        upsert =
          key: value: attrs:
          attrs // { ${key} = value; };

        default =
          key: value: attrs:
          if attrs |> self.containsKey key then attrs else attrs // { ${key} = value; };

        update =
          key: f: attrs:
          if attrs |> self.containsKey key then attrs // { ${key} = f attrs.${key}; } else attrs;

        update' =
          key: f: attrs:
          if attrs |> self.containsKey key then
            attrs // { ${key} = f attrs.${key}; }
          else
            throw "Attrs.update': missing key '${key}'";

        rename =
          old: new: attrs:
          if attrs |> self.containsKey old then
            (attrs |> self.remove old) // { ${new} = attrs.${old}; }
          else
            attrs;

        getPath =
          path: attrs:
          path |> std.List.fold (std.Option.Some attrs) (acc: key: acc |> std.Option.flatMap (self.get key));

        getPath' =
          path: attrs:
          attrs
          |> self.getPath path
          |> std.Option.expect' "Attrs.getPath': missing path '${path |> std.String.join "."}'";

        containsPath = path: attrs: attrs |> self.getPath path |> std.Value.lte std.Option.Some;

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
                      k = path |> std.List.get' i;
                      base = if cur |> std.Value.lte self then cur else self.empty;
                      child = base |> self.get k |> std.Option.unwrapOr self.empty;
                    in
                    base // { ${k} = go (i + 1) child; };
              in
              go 0 attrs
            );

        fromPath =
          std.doc
            "Builds a nested attrset placing `value` at `path` (e.g. `fromPath [ \"a\" \"b\" ] 1 == { a.b = 1; }`)."
            (path: value: self.empty |> self.setPath path value);

        removePath =
          std.doc "Removes the leaf attribute at nested `path` inside `attrs` if present (dual of `Attrs.setPath`)."
            (
              path: attrs:
              let
                len = std.List.length path;
                go =
                  i: cur:
                  if i >= len || !(cur |> std.Value.lte self) then
                    cur
                  else
                    let
                      k = path |> std.List.get' i;
                    in
                    if !(cur |> self.containsKey k) then
                      cur
                    else if i == len - 1 then
                      cur |> self.remove k
                    else
                      cur // { ${k} = go (i + 1) cur.${k}; };
              in
              go 0 attrs
            );

        mapKeys = std.doc "Maps a function over attrset keys (`attrs |> Attrs.mapKeys f`)." (
          f: attrs:
          attrs
          |> self.entries
          |> std.List.map ({ name, value }: { name = f name; inherit value; })
          |> self.fromEntries
        );

        mapValues = std.doc "Maps a function over attrset values (`attrs |> Attrs.mapValues f`)." (
          f: self.map (_: f)
        );

        mapEntries =
          f: attrs:
          attrs
          |> self.map f
          |> self.values
          |> self.fromEntries;

        Values =
          std.doc "Value-focused `Producer`, `Filterable`, `Foldable`, and `Traversable` dictionary for attrsets (like Haskell's `Map k`)."
          <| std.object (
            { self, std, ... }:
            std.test.suite {
              filterable- = std.test.specOf std.Filterable;
              traversable- = std.test.specOf std.Traversable;
              target = self;
              values = [
                { }
                {
                  a = 1;
                  b = 2;
                }
              ];
              f = x: x + 1;
              g = x: x * 2;
              pred = x: x > 1;
            }
            <| {
              filterable- = std.Filterable;
              traversable- = std.Traversable;

              map = std.Attrs.mapValues;
              filterMap = f: std.Attrs.filterMap (_: f);
              fold =
                init: f: attrs:
                attrs |> std.Attrs.values |> std.List.fold init f;
              traverse =
                A: f: attrs:
                attrs
                |> std.Attrs.entries
                |> std.List.fold (A.pure std.Attrs.empty) (
                  acc:
                  { name, value }:
                  A.pure (m: v: m // { ${name} = v; }) |> A.apply acc |> A.apply (f value)
                );
            }
          );
      }
      )
    );
}
