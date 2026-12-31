{ std }:
std.document ''
  Attribute set type (`Reducible`, `Filterable`, `IndexedTraversable`, callable as `std.Attrs Value`) and pipe-last attrs operations (`map`/`filter`/`filterMap` act on values; `imap`/`ifilter`/`ifilterMap` and `kmap`/`kfilter`/`kfilterMap` pass keys).
''
<| std.object (
  self:
  std.test.suite {
    reducible- = (std.metadataOf' std.Reducible).std.test.spec;
    filterable- = (std.metadataOf' std.Filterable).std.test.spec;
    traversable- = (std.metadataOf' std.IndexedTraversable).std.test.spec;
    target = self;
    values = [
      { }
      { a = 1; }
      {
        a = 2;
        b = 3;
      }
    ];
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
    pred = std.Integer.gt 1;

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
          sample = {
            a = 1;
            b = 2;
            c = 3;
          };
        in
        (
          (
            sample
            |> self.select [
              "a"
              "c"
            ]
          ) == {
            a = 1;
            c = 3;
          }
          &&
            (sample |> self.omit [ "b" ]) == {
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
          |> self.mapKeys (key: "k_${key}")
        )
        |> std.test.eq {
          k_a = 1;
          k_b = 2;
        };
      traverseValidation =
        let
          checkPositive =
            value:
            if value |> std.Integer.gt 0 then
              std.Validation.Valid value
            else
              std.Validation.Invalid [ "bad:${std.Integer.toString value}" ];
        in
        (
          {
            a = 1;
            b = -2;
            c = 0;
          }
          |> self.traverse std.Validation checkPositive
        )
        |> std.test.eq (
          std.Validation.Invalid [
            "bad:-2"
            "bad:0"
          ]
        );
      combineRecursive =
        let
          base = {
            a = {
              x = 1;
              y = {
                keep = true;
                replace = "old";
              };
            };
            onlyBase = 10;
            scalarToAttrs = 1;
            attrsToScalar = {
              nested = 1;
            };
            derivation = {
              type = "derivation";
              name = "old";
              keep = 1;
            };
            option = std.Option.Some {
              keep = 1;
            };
            schema = std.Value.Attrs {
              fields.a = std.Integer;
            };
            lazyOverridden = throw "must not force overridden field";
            lazyUntouched = throw "must not force untouched field";
          };
          overrides = {
            a = {
              y = {
                replace = "new";
                added = 2;
              };
              z = 3;
            };
            onlyOverride = 20;
            scalarToAttrs = {
              now = "attrs";
            };
            attrsToScalar = 99;
            derivation = {
              type = "derivation";
              name = "new";
            };
            option = std.Option.None;
            schema = std.Value.Attrs {
              fields.b = std.String;
            };
            lazyOverridden = "safe";
          };
          merged = base |> self.combineRecursive overrides;
          selfBase = std.evaluate {
            nested = {
              base- = {
                a = 1;
              };
              b = 2;
              __hidden = 99;
            };
          };
          selfOverrides = std.evaluate {
            nested = {
              b = 20;
              c = 3;
            };
          };
        in
        {
          nestedRightBiased =
            merged.a
            |> std.test.eq {
              x = 1;
              y = {
                keep = true;
                replace = "new";
                added = 2;
              };
              z = 3;
            };
          disjointKeys = (merged.onlyBase == 10 && merged.onlyOverride == 20) |> std.test.ok;
          mismatchedKindsReplace =
            (merged.scalarToAttrs == { now = "attrs"; } && merged.attrsToScalar == 99) |> std.test.ok;
          doesNotRecurseIntoAtoms =
            (
              merged.derivation == {
                type = "derivation";
                name = "new";
              }
              && merged.option == std.Option.None
            )
            |> std.test.ok;
          doesNotRecurseIntoLattices =
            merged.schema |> std.test.eq (std.Value.Attrs { fields.b = std.String; });
          lazyOnOverriddenAndUntouched = merged.lazyOverridden |> std.test.eq "safe";
          projectsSelfObjects =
            (selfBase |> self.combineRecursive selfOverrides)
            |> std.test.eq {
              nested = {
                a = 1;
                b = 20;
                c = 3;
              };
            };
        };
      concatRightBiased =
        (
          [
            {
              a = 1;
              b = 2;
            }
            {
              b = 20;
              c = 3;
            }
            { c = 30; }
          ]
          |> self.concat
        )
        |> std.test.eq {
          a = 1;
          b = 20;
          c = 30;
        };
      zipWithMergesByKey =
        (
          [
            {
              a = 1;
              b = 2;
            }
            {
              b = 3;
              c = 4;
            }
          ]
          |> self.zipWith (_: std.Integer.sum)
        )
        |> std.test.eq {
          a = 1;
          b = 5;
          c = 4;
        };
      selfObjectProjectsRegularSlots =
        let
          sample = std.evaluate {
            base- = {
              a = 1;
            };
            b = 2;
            __hidden = 99;
          };
          updated = sample |> self.upsert "c" 3;
          removed = sample |> self.remove "a";
        in
        (
          (sample |> self.keys) == [
            "a"
            "b"
          ]
          &&
            (sample |> self.values) == [
              1
              2
            ]
          && (sample |> self.containsKey "a")
          && !(sample |> self.containsKey "__mirror")
          && !(sample |> self.containsKey "__hidden")
          && !(sample |> self.containsKey "base-")
          &&
            (sample |> self.map (std.Integer.mul 10)) == {
              a = 10;
              b = 20;
            }
          && !std.isObject updated
          &&
            updated == {
              a = 1;
              b = 2;
              c = 3;
            }
          && !std.isObject removed
          && removed == { b = 2; }
        )
        |> std.test.ok;
      plainDataPreservesAllKeys =
        let
          raw = {
            __mirror = value: value;
            __hidden = 1;
            "base-" = 2;
          };
        in
        (
          !std.isObject raw
          &&
            (raw |> self.keys) == [
              "__hidden"
              "__mirror"
              "base-"
            ]
          && (raw |> self.containsKey "__mirror")
          && (raw |> self.containsKey "__hidden")
          && (raw |> self.containsKey "base-")
        )
        |> std.test.ok;
    };
  }
  <| (
    let
      toPlain =
        attrs: if std.isObject attrs then self.keys attrs |> self.fromKeys (key: attrs.${key}) else attrs;
    in
    std.Value.Parameterized (Attrs: Attrs std.Any) (type: std.Value.Attrs { rest = type; })
    // {
      reducible- = std.Reducible;
      filterable- = std.Filterable;
      traversable- = std.IndexedTraversable;

      empty = std.atom { };
      keys =
        attrs:
        let
          mirror = std.mirrorOf attrs;
        in
        (mirror ? __value)
        |> std.Bool.branch (
          mirror.__value.slots
          |> std.__builtins.attrNames
          |> std.List.filter (name: !std.kernel.slot.isParent name)
        ) (std.__builtins.attrNames attrs);
      values =
        attrs:
        if std.isObject attrs then
          self.keys attrs |> std.List.map (key: attrs.${key})
        else
          std.__builtins.attrValues attrs;
      fromEntries = std.__builtins.listToAttrs;
      imap =
        fn: attrs:
        if std.isObject attrs then
          self.keys attrs |> self.fromKeys (key: fn key attrs.${key})
        else
          std.__builtins.mapAttrs fn attrs;
      kmap = self.imap;
      map = fn: self.imap (_: fn);

      fromKeys =
        fn: keys:
        keys
        |> std.List.map (name: {
          inherit name;
          value = fn name;
        })
        |> self.fromEntries;

      entries = attrs: attrs |> self.imap (name: value: { inherit name value; }) |> self.values;

      containsKey =
        key: attrs:
        if std.isObject attrs then std.kernel.slot.isRegular key && (attrs ? ${key}) else attrs ? ${key};
      get = key: attrs: (attrs |> self.containsKey key) |> std.Bool.thenSome attrs.${key};

      length = attrs: attrs |> self.keys |> std.List.length;
      isEmpty = attrs: self.length attrs |> std.Integer.eq 0;
      remove = key: self.omit [ key ];
      omit = std.document "Drops the listed `keys` from `attrs` (dual of `std.Attrs.select`)." (
        keys: attrs: std.__builtins.removeAttrs (toPlain attrs) keys
      );
      containsValue = value: attrs: attrs |> self.values |> std.List.contains value;
      get' =
        key: attrs: attrs |> self.get key |> std.Option.expect' "std.Attrs.get': missing key '${key}'";

      ifilter =
        pred: attrs:
        attrs
        |> self.omit (
          attrs |> self.keys |> std.List.filter (name: pred name attrs.${name} |> std.Bool.not)
        );
      kfilter = self.ifilter;

      ifilterMap =
        fn: attrs:
        attrs
        |> self.entries
        |> std.List.filterMap (
          { name, value }:
          fn name value
          |> std.Option.map (mapped: {
            inherit name;
            value = mapped;
          })
        )
        |> self.fromEntries;
      kfilterMap = self.ifilterMap;

      filterMap = fn: self.ifilterMap (_: fn);

      fold =
        init: fn: attrs:
        attrs |> self.values |> std.List.fold init fn;

      itraverse =
        applicable: transform: attrs:
        attrs
        |> self.entries
        |> std.List.fold (applicable.pure self.empty) (
          acc:
          { name, value }:
          applicable.pure (record: item: record // { ${name} = item; })
          |> applicable.apply acc
          |> applicable.apply (transform name value)
        );

      combine = overrides: base: toPlain base // toPlain overrides;

      combineRecursive =
        std.document
          "Recursively merges `overrides` into `base` (right-biased: nested attrsets merge, while scalars, lists, atoms, and lattices in `overrides` replace `base`)."
          (
            overrides: base:
            let
              isMergeable = value: !std.Value.isLattice value && (value |> std.Value.lte self);
            in
            base
            |> self.combine (
              overrides
              |> self.imap (
                key: value:
                base
                |> self.get key
                |> std.Option.filter (_: isMergeable value)
                |> std.Option.filter isMergeable
                |> std.Option.mapOr value (self.combineRecursive value)
              )
            )
          );

      concat =
        std.document
          "Merges a list of attrsets right-biased (`//`) using balanced binary splitting (`O(m log n)`)."
          (
            list:
            let
              mergeRange =
                start: end:
                if (end |> std.Integer.sub start) == 1 then
                  toPlain (list |> std.List.get' start)
                else
                  let
                    mid = (start + end) |> std.Integer.div' 2;
                  in
                  mergeRange start mid // mergeRange mid end;
            in
            if std.List.isEmpty list then self.empty else mergeRange 0 (std.List.length list)
          );

      select =
        keys: attrs:
        keys
        |> std.List.filterMap (
          key:
          attrs
          |> self.get key
          |> std.Option.map (value: {
            name = key;
            inherit value;
          })
        )
        |> self.fromEntries;

      intersect = mask: self.select (mask |> self.keys);

      zipWith =
        std.document
          "Merges a list of attrsets by applying `fn key values` to all values present for each key."
          (fn: list: std.__builtins.zipAttrsWith fn (list |> std.List.map toPlain));

      upsert =
        key: value: attrs:
        toPlain attrs // { ${key} = value; };

      default = key: value: std.Function.applyIfNotBy (self.containsKey key) (self.upsert key value);

      update =
        key: fn: attrs:
        attrs |> self.get key |> std.Option.mapOr attrs (value: attrs |> self.upsert key (fn value));

      update' =
        key: fn: attrs:
        attrs |> self.upsert key (fn (attrs |> self.get' key));

      rename =
        old: new: attrs:
        attrs
        |> self.get old
        |> std.Option.mapOr attrs (value: attrs |> self.remove old |> self.upsert new value);

      getPath =
        path: attrs:
        path |> std.List.fold (std.Option.Some attrs) (acc: key: acc |> std.Option.flatMap (self.get key));

      getPath' =
        path: attrs:
        attrs
        |> self.getPath path
        |> std.Option.expect' "std.Attrs.getPath': missing path '${path |> std.String.join "."}'";

      containsPath =
        path: attrs: attrs |> self.getPath path |> std.Option.mapOr false (std.Function.const true);

      setPath =
        std.document
          "Sets `value` at nested `path` inside `attrs`, creating intermediate attrsets as needed."
          (
            path: value: attrs:
            std.Function.fix
              (
                step:
                { remaining, curr }:
                remaining
                |> std.List.head
                |> std.Option.match {
                  None = std.Function.const value;
                  Some =
                    key:
                    let
                      base = (curr |> std.Value.lte self) |> std.Bool.branch curr self.empty;
                      child = base |> self.get key |> std.Option.unwrapOr self.empty;
                    in
                    base
                    |> self.upsert key (step {
                      remaining = remaining |> std.List.tail';
                      curr = child;
                    });
                }
              )
              {
                remaining = path;
                curr = attrs;
              }
          );

      fromPath =
        std.document
          "Builds a nested attrset placing `value` at `path` (e.g. `fromPath [ \"a\" \"b\" ] 1 == { a.b = 1; }`)."
          (path: value: self.empty |> self.setPath path value);

      removePath =
        std.document
          "Removes the leaf attribute at nested `path` inside `attrs` if present (dual of `std.Attrs.setPath`)."
          (
            path: attrs:
            std.Function.fix
              (
                step:
                { remaining, curr }:
                (curr |> std.Value.lte self)
                |> std.Bool.branch (
                  remaining
                  |> std.List.head
                  |> std.Option.match {
                    None = std.Function.const curr;
                    Some =
                      key:
                      let
                        rest = remaining |> std.List.tail';
                      in
                      curr
                      |> self.get key
                      |> std.Option.mapOr curr (
                        child:
                        std.List.isEmpty rest
                        |> std.Bool.branch (curr |> self.remove key) (
                          curr
                          |> self.upsert key (step {
                            remaining = rest;
                            curr = child;
                          })
                        )
                      );
                  }
                ) curr
              )
              {
                remaining = path;
                curr = attrs;
              }
          );

      mapKeys = std.document "Maps a function over attrset keys (`attrs |> std.Attrs.mapKeys fn`)." (
        fn: attrs:
        attrs
        |> self.entries
        |> std.List.map (
          { name, value }: {
            name = fn name;
            inherit value;
          }
        )
        |> self.fromEntries
      );

      mapEntries =
        fn: attrs:
        attrs
        |> self.imap fn
        |> self.values
        |> self.fromEntries;
    }
  )
)
