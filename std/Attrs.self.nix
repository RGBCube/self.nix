{ std }:
std.document ''
  Attribute set contract (`Reducible`, `KeyedFilterable`, `KeyedTraversable`, callable as `std.Attrs Value`) and pipe-last attrs operations (`map`/`filter`/`filterMap` act on values; `*WithKey` pass keys).
''
<| std.define (
  self:
  std.test {
    reducible- = std.test.of' std.Reducible;
    keyedFilterable- = std.test.of' std.KeyedFilterable;
    keyedTraversable- = std.test.of' std.KeyedTraversable;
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
        { }
        |> self.setPath [ "a" "b" ] 42
        |> std.test.eq {
          a.b = 42;
        };
      getPath =
        {
          a.b = 42;
        }
        |> self.getPath [
          "a"
          "b"
        ]
        |> std.test.eq (std.Option.Some 42);
      removePath =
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
        |> std.test.ok;
      mapKeys =
        {
          a = 1;
          b = 2;
        }
        |> self.mapKeys (key: "k_${key}")
        |> std.test.eq {
          k_a = 1;
          k_b = 2;
        };
      keyedFoldsAndFilters =
        let
          scores = {
            alice = 10;
            bob = 20;
            carol = 15;
          };
        in
        (scores |> self.allWithKey (key: value: !(std.String.isEmpty key) && (value |> std.Integer.gte 10)))
        &&
          (scores |> self.findWithKey (key: value: key == "bob" && value == 20)) == std.Option.Some {
            key = "bob";
            value = 20;
          }
        && (scores |> self.partitionWithKey (key: _: key != "bob")) == {
          matched = {
            alice = 10;
            carol = 15;
          };
          rest = {
            bob = 20;
          };
        }
        && (scores |> self.max) == std.Option.Some 20
        && (scores |> self.min) == std.Option.Some 10
        |> std.test.ok;
      traverseValidation =
        let
          checkPositive =
            value:
            value
            |> std.Integer.gt 0
            |> std.Bool.branch (std.Validation.Valid value) (
              std.Validation.Invalid [ "bad:${std.Integer.display value}" ]
            );
        in
        {
          a = 1;
          b = -2;
          c = 0;
        }
        |> self.traverse std.Validation checkPositive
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
            contract = std.Contract.Attrs {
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
            contract = std.Contract.Attrs {
              fields.b = std.String;
            };
            lazyOverridden = "safe";
          };
          merged = base |> self.combineRecursive overrides;
          selfBase = std.object {
            nested = {
              base- = {
                a = 1;
              };
              b = 2;
              __hidden = 99;
            };
          };
          selfOverrides = std.object {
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
          disjointKeys = merged.onlyBase == 10 && merged.onlyOverride == 20 |> std.test.ok;
          mismatchedKindsReplace =
            merged.scalarToAttrs == { now = "attrs"; } && merged.attrsToScalar == 99 |> std.test.ok;
          doesNotRecurseIntoAtoms =
            merged.derivation == {
              type = "derivation";
              name = "new";
            }
            && merged.option == std.Option.None
            |> std.test.ok;
          doesNotRecurseIntoContracts =
            merged.contract |> std.test.eq (std.Contract.Attrs { fields.b = std.String; });
          lazyOnOverriddenAndUntouched = merged.lazyOverridden |> std.test.eq "safe";
          projectsSelfObjects =
            selfBase
            |> self.combineRecursive selfOverrides
            |> std.test.eq {
              nested = {
                a = 1;
                b = 20;
                c = 3;
              };
            };
        };
      concatRightBiased =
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
        |> std.test.eq {
          a = 1;
          b = 20;
          c = 30;
        };
      flatMapCombineWithDifferenceUpdatePathMapRecursive =
        (
          {
            a = 1;
            b = 2;
          }
          |> self.flatMapWithKey (key: value: {
            "${key}" = value;
            "${key}2" = value |> std.Integer.mul 2;
          })
        ) == {
          a = 1;
          a2 = 2;
          b = 2;
          b2 = 4;
        }
        &&
          (
            {
              a = 1;
              b = 2;
            }
            |> self.combineWith (_: left: right: left + right) {
              b = 10;
              c = 3;
            }
          ) == {
            a = 1;
            b = 12;
            c = 3;
          }
        &&
          (
            {
              a = 1;
              b = 2;
              c = 3;
            }
            |> self.difference { b = 99; }
          ) == {
            a = 1;
            c = 3;
          }
        &&
          (
            { a.b = 5; }
            |> self.updatePath [
              "a"
              "b"
            ] (std.Integer.add 1)
          ) == { a.b = 6; }
        &&
          (
            { a.b = 5; }
            |> self.updatePath [
              "a"
              "missing"
            ] (std.Integer.add 1)
          ) == { a.b = 5; }
        &&
          (
            {
              a = {
                x = 1;
                opt = std.Option.Some 2;
              };
              b = 3;
            }
            |> self.mapRecursiveWithPath (path: value: "${std.Path.display path}=${std.Contract.describe value}")
          ) == {
            a = {
              x = "$.a.x=1";
              opt = "$.a.opt=std.Option.Some<2>";
            };
            b = "$.b=3";
          }
        &&
          (
            {
              a = 1;
              b = 2;
            }
            |> self.filterKeys (std.cmp.eq "a")
          ) == { a = 1; }
        &&
          (
            {
              a = 1;
              b = 2;
            }
            |> self.keyOf 2
          ) == std.Option.Some "b"
        |> std.test.ok;
      recursiveFoldFilterAndFlattenPaths =
        let
          nested = {
            a = {
              b = 3;
              c = 4;
            };
            d = 5;
          };
        in
        (nested |> self.flattenPaths) == [
          {
            path = [
              "a"
              "b"
            ];
            value = 3;
          }
          {
            path = [
              "a"
              "c"
            ];
            value = 4;
          }
          {
            path = [ "d" ];
            value = 5;
          }
        ]
        && (nested |> self.flattenPaths |> self.unflattenPaths) == nested
        && (nested |> self.foldRecursive 0 std.Integer.add) == 12
        && (nested |> self.filterRecursive std.Integer.isOdd) == {
          a.b = 3;
          d = 5;
        }
        && (
          {
            a.b = 2;
            c = 3;
          }
          |> self.filterRecursive std.Integer.isOdd
        ) == { c = 3; }
        |> std.test.ok;
      updatePathBangMissingThrows =
        { a.b = 5; }
        |> self.updatePath' [
          "a"
          "missing"
        ] (std.Integer.add 1)
        |> std.test.throws;
      concatWithMergesByKey =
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
        |> self.concatWith (_: std.Integer.sum)
        |> std.test.eq {
          a = 1;
          b = 5;
          c = 4;
        };
      selfObjectProjectsRegularSlots =
        let
          sample = std.object {
            base- = {
              a = 1;
            };
            b = 2;
            __hidden = 99;
          };
          updated = sample |> self.set "c" 3;
          removed = sample |> self.remove "a";
        in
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
        && !(sample |> self.containsKey "__metadata")
        && !(sample |> self.containsKey "__hidden")
        && !(sample |> self.containsKey "base-")
        &&
          (sample |> self.map (std.Integer.mul 10)) == {
            a = 10;
            b = 20;
          }
        && !std.object.is updated
        &&
          updated == {
            a = 1;
            b = 2;
            c = 3;
          }
        && !std.object.is removed
        && removed == { b = 2; }
        |> std.test.ok;
      plainDataPreservesAllKeys =
        let
          raw = {
            __metadata = value: value;
            __hidden = 1;
            "base-" = 2;
          };
        in
        !std.object.is raw
        &&
          (raw |> self.keys) == [
            "__hidden"
            "__metadata"
            "base-"
          ]
        && (raw |> self.containsKey "__metadata")
        && (raw |> self.containsKey "__hidden")
        && (raw |> self.containsKey "base-")
        |> std.test.ok;
    };
  }
  <| (
    let
      toPlain = std.Function.applyIfBy std.object.is (
        attrs: self.keys attrs |> self.fromKeys (key: attrs.${key})
      );
    in
    std.Contract.Parameterized (Attrs: Attrs std.Any) (value: std.Contract.Attrs { rest = value; })
    // {
      reducible- = std.Reducible;
      keyedFilterable- = std.KeyedFilterable;
      keyedTraversable- = std.KeyedTraversable;

      empty = std.atom { };
      keys =
        std.alias [ "attrNames" ]
        <| (
          attrs:
          std.object.is attrs
          |> std.Bool.branch (
            (std.metadata.of' attrs).std.object.slots
            |> std.__builtins.attrNames
            |> std.List.filter (name: !std.kernel.slot.isParent name)
          ) (std.__builtins.attrNames attrs)
        );
      values =
        std.alias [ "attrValues" ]
        <| (
          attrs:
          std.object.is attrs
          |> std.Bool.branch (self.keys attrs |> std.List.map (key: attrs.${key})) (
            std.__builtins.attrValues attrs
          )
        );
      fromEntries = std.alias [ "listToAttrs" ] <| std.__builtins.listToAttrs;
      mapWithKey =
        fn: attrs:
        std.object.is attrs
        |> std.Bool.branch (self.keys attrs |> self.fromKeys (key: fn key attrs.${key})) (
          std.__builtins.mapAttrs fn attrs
        );
      map = fn: self.mapWithKey (_: fn);

      fromKeys =
        std.alias [ "genAttrs" ]
        <| (
          fn: keys:
          keys
          |> std.List.map (name: {
            inherit name;
            value = fn name;
          })
          |> self.fromEntries
        );

      entries =
        std.alias [ "attrsToList" ]
        <| (attrs: attrs |> self.mapWithKey (name: value: { inherit name value; }) |> self.values);

      containsKey =
        std.alias [ "hasAttr" ]
        <| (
          key: attrs:
          std.object.is attrs
          |> std.Bool.branch (std.kernel.slot.isRegular key && attrs ? ${key}) (attrs ? ${key})
        );
      get = key: attrs: attrs |> self.containsKey key |> std.Bool.thenSome attrs.${key};

      length = attrs: attrs |> self.keys |> std.List.length;
      isEmpty = attrs: self.length attrs |> std.Integer.eq 0;
      remove = key: self.omit [ key ];
      omit =
        std.document "Drops the listed `keys` from `attrs` (dual of `std.Attrs.select`)."
        <| std.alias [ "removeAttrs" ]
        <| (keys: attrs: std.__builtins.removeAttrs (toPlain attrs) keys);
      get' =
        key: attrs: attrs |> self.get key |> std.Option.expect' "std.Attrs.get': missing key '${key}'";

      filterMapWithKey =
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

      fold =
        init: fn: attrs:
        attrs |> self.values |> std.List.fold init fn;

      traverseWithKey =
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
          "Recursively merges `overrides` into `base` (right-biased: nested attrsets merge, while scalars, lists, atoms, and contracts in `overrides` replace `base`)."
        <| std.alias [
          "recursiveUpdate"
          "deepMerge"
        ]
        <| (
          overrides: base:
          let
            isMergeable = value: !std.Contract.is value && (value |> std.Contract.lte self);
          in
          base
          |> self.combine (
            overrides
            |> self.mapWithKey (
              key: value:
              base
              |> self.get key
              |> std.Option.filter (_: isMergeable value)
              |> std.Option.filter isMergeable
              |> std.Option.mapOr value (self.combineRecursive value)
            )
          )
        );

      combineWith =
        std.document
          "Merges two attrsets, resolving duplicate keys via `fn key leftValue rightValue` (`left |> std.Attrs.combineWith fn right`)."
        <| std.alias [ "unionWith" ]
        <| (
          fn: right: left:
          [
            left
            right
          ]
          |> self.concatWith (
            key: values:
            values |> std.List.length |> std.Integer.eq 1
            |> std.Bool.branch (std.List.head' values) (
              fn key (values |> std.List.get' 0) (values |> std.List.get' 1)
            )
          )
        );

      flatMapWithKey =
        std.document
          "Maps each `key -> value` to an attrset and merges all results right-biased (`attrs |> std.Attrs.flatMapWithKey fn`)."
        <| std.alias [ "concatMapAttrs" ]
        <| (fn: attrs: attrs |> self.mapWithKey fn |> self.values |> self.concat);

      flatMap =
        std.document "Maps each value to an attrset and merges all results right-biased."
        <| (fn: self.flatMapWithKey (_: fn));

      concat =
        std.document
          "Merges a list of attrsets right-biased (`//`) using balanced binary splitting (`O(m log n)`)."
          (
            list:
            let
              mergeRange =
                start: end:
                (end |> std.Integer.sub start) == 1
                |> std.Bool.branch (toPlain (list |> std.List.get' start)) (
                  let
                    mid = start + end |> std.Integer.div' 2;
                  in
                  mergeRange start mid // mergeRange mid end
                );
            in
            std.List.isEmpty list |> std.Bool.branch self.empty (mergeRange 0 (std.List.length list))
          );

      select =
        std.alias [
          "getAttrs"
          "pick"
        ]
        <| (
          keys: attrs:
          keys |> std.List.filter (key: attrs |> self.containsKey key) |> self.fromKeys (key: attrs.${key})
        );

      intersect =
        std.alias [ "intersectAttrs" ]
        <| (mask: attrs: std.__builtins.intersectAttrs (toPlain mask) (toPlain attrs));

      difference =
        std.document "Drops all keys present in `mask` from `attrs` (dual of `std.Attrs.intersect`)."
        <| (mask: attrs: attrs |> self.omit (self.keys mask));

      concatWith =
        std.document
          "Merges a list of attrsets by applying `fn key values` to all values present for each key."
        <| std.alias [
          "zipWith"
          "zipAttrsWith"
        ]
        <| (fn: list: std.__builtins.zipAttrsWith fn (list |> std.List.map toPlain));

      set =
        key: value: attrs:
        toPlain attrs // { ${key} = value; };

      default = key: value: std.Function.applyIfNotBy (self.containsKey key) (self.set key value);

      update =
        key: fn: attrs:
        attrs |> self.get key |> std.Option.mapOr attrs (value: attrs |> self.set key (fn value));

      update' =
        key: fn: attrs:
        attrs
        |> self.set key (fn (attrs |> self.get' key))
        |> std.throwIf (!(attrs |> self.containsKey key)) "std.Attrs.update': missing key '${key}'";

      rename =
        old: new: attrs:
        attrs
        |> self.get old
        |> std.Option.mapOr attrs (value: attrs |> self.remove old |> self.set new value);

      getPath =
        std.alias [ "attrByPath" ]
        <| (
          path: attrs:
          path |> std.List.fold (std.Option.Some attrs) (acc: key: acc |> std.Option.flatMap (self.get key))
        );

      getPath' =
        path: attrs:
        attrs
        |> self.getPath path
        |> std.Option.expect' "std.Attrs.getPath': missing path '${std.Path.display path}'";

      containsPath =
        std.alias [ "hasAttrByPath" ]
        <| (path: attrs: !(attrs |> self.getPath path |> std.Option.isEmpty));

      setPath =
        std.document
          "Sets `value` at nested `path` inside `attrs`, creating intermediate attrsets as needed."
        <| std.alias [ "setAttrByPath" ]
        <| (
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
                    base = curr |> std.Contract.lte self |> std.Bool.branch curr self.empty;
                    child = base |> self.get key |> std.Option.unwrapOr self.empty;
                  in
                  base
                  |> self.set key (step {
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

      updatePath =
        std.document "Updates the value at nested `path` using `fn` if present, otherwise returns `attrs` unchanged."
        <| (
          path: fn: attrs:
          attrs |> self.getPath path |> std.Option.mapOr attrs (value: attrs |> self.setPath path (fn value))
        );

      updatePath' =
        std.document "Updates the value at nested `path` using `fn`, throwing if absent."
        <| (
          path: fn: attrs:
          attrs
          |> self.setPath path (fn (attrs |> self.getPath' path))
          |> std.throwIf (!(attrs |> self.containsPath path)) "std.Attrs.updatePath': missing path '${std.Path.display path}'"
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
                curr
                |> std.Contract.lte self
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
                          |> self.set key (step {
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

      mapKeys =
        std.document "Maps a function over attrset keys (`attrs |> std.Attrs.mapKeys fn`)."
        <| std.alias [ "mapAttrs'" ]
        <| (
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
        std.alias [ "mapAttrs'" ]
        <| (
          fn: attrs:
          attrs
          |> self.mapWithKey fn
          |> self.values
          |> self.fromEntries
        );

      mapRecursiveWithPath =
        std.document
          "Recursively maps `fn path value` over leaf values of nested attrsets (stops at atoms and contracts)."
        <| std.alias [ "mapAttrsRecursive" ]
        <| (
          fn:
          let
            isRecurse = value: !std.Contract.is value && (value |> std.Contract.lte self);
          in
          std.Function.fix (
            step: path: attrs:
            attrs
            |> self.mapWithKey (
              key: value:
              let
                nextPath = path ++ [ key ];
              in
              isRecurse value |> std.Bool.branch (step nextPath value) (fn nextPath value)
            )
          ) std.Path.root
        );

      mapRecursive =
        std.document
          "Recursively maps `fn value` over leaf values of nested attrsets (stops at atoms and contracts)."
        <| std.alias [ "mapAttrsRecursive" ]
        <| (fn: self.mapRecursiveWithPath (_: fn));

      foldRecursiveWithPath =
        std.document
          "Recursively folds leaf values of nested attrsets with their `std.Path` (`attrs |> std.Attrs.foldRecursiveWithPath init (acc: path: value: ...)`)."
        <| (
          init: fn:
          let
            isRecurse = value: !std.Contract.is value && (value |> std.Contract.lte self);
          in
          std.Function.fix (
            step: path: acc: attrs:
            attrs
            |> self.foldWithKey acc (
              acc': key: value:
              let
                nextPath = path ++ [ key ];
              in
              isRecurse value |> std.Bool.branch (step nextPath acc' value) (fn acc' nextPath value)
            )
          ) std.Path.root init
        );

      foldRecursive =
        std.document
          "Recursively folds leaf values of nested attrsets (`attrs |> std.Attrs.foldRecursive init (acc: value: ...)`)."
        <| std.alias [ "collect" ]
        <| (init: fn: self.foldRecursiveWithPath init (acc: _: fn acc));

      flattenPaths =
        std.document
          "Flattens nested attrsets into a list of `{ path; value; }` entries (`{ a.b = 3; } -> [ { path = [ \"a\" \"b\" ]; value = 3; } ]`)."
        <| std.alias [ "collect" ]
        <| self.foldRecursiveWithPath std.List.empty (acc: path: value: acc ++ [ { inherit path value; } ]);

      unflattenPaths =
        std.document
          "Reconstructs a nested attrset from a list of `{ path; value; }` entries (dual of `std.Attrs.flattenPaths`)."
        <| std.List.fold self.empty (acc: { path, value }: acc |> self.setPath path value);

      filterRecursiveWithPath =
        std.document
          "Recursively filters leaf values of nested attrsets by `pred path value`, pruning nested attrsets that become empty."
        <| std.alias [ "filterAttrsRecursive" ]
        <| (
          pred:
          let
            isRecurse = value: !std.Contract.is value && (value |> std.Contract.lte self);
          in
          std.Function.fix (
            step: path: attrs:
            attrs
            |> self.filterMapWithKey (
              key: value:
              let
                nextPath = path ++ [ key ];
              in
              isRecurse value
              |> std.Bool.branch (
                let
                  filtered = step nextPath value;
                in
                !self.isEmpty filtered |> std.Bool.thenSome filtered
              ) (pred nextPath value |> std.Bool.thenSome value)
            )
          ) std.Path.root
        );

      filterRecursive =
        std.document
          "Recursively filters leaf values of nested attrsets by `pred value`, pruning nested attrsets that become empty."
        <| std.alias [ "filterAttrsRecursive" ]
        <| (pred: self.filterRecursiveWithPath (_: pred));
    }
  )
)
