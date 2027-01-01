{ std }:
let
  inherit (std) Attrs;
  words = std.String.words;
  nums = text: text |> std.String.words |> std.List.map std.Integer.parse';
in
std.test {
  reducible- = std.test.of' std.Reducible;
  keyedFilterable- = std.test.of' std.KeyedFilterable;
  keyedTraversable- = std.test.of' std.KeyedTraversable;
  target = Attrs;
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
    setPath = { } |> Attrs.setPath (words "a b") 42 |> std.test.eq { a.b = 42; };
    getPath = { a.b = 42; } |> Attrs.getPath (words "a b") |> std.test.eq (std.Option.Some 42);
    removePath =
      {
        a = {
          b = 1;
          c = 2;
        };
      }
      |> Attrs.removePath (words "a b")
      |> std.test.eq { a.c = 2; };

    select =
      {
        a = 1;
        b = 2;
        c = 3;
      }
      |> Attrs.select (words "a c")
      |> std.test.eq {
        a = 1;
        c = 3;
      };

    omit =
      {
        a = 1;
        b = 2;
        c = 3;
      }
      |> Attrs.omit [ "b" ]
      |> std.test.eq {
        a = 1;
        c = 3;
      };

    mapKeys =
      {
        a = 1;
        b = 2;
      }
      |> Attrs.mapKeys (key: "k_${key}")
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
      {
        allWithKey =
          scores
          |> Attrs.allWithKey (key: value: !(std.String.isEmpty key) && (value |> std.Integer.gte 10))
          |> std.test.ok;
        findWithKey =
          scores
          |> Attrs.findWithKey (key: value: key == "bob" && value == 20)
          |> std.test.eq (
            std.Option.Some {
              key = "bob";
              value = 20;
            }
          );
        partitionWithKey =
          scores
          |> Attrs.partitionWithKey (key: _: key != "bob")
          |> std.test.eq {
            matched = {
              alice = 10;
              carol = 15;
            };
            rest.bob = 20;
          };
        minMax =
          (scores |> Attrs.max) == std.Option.Some 20 && (scores |> Attrs.min) == std.Option.Some 10
          |> std.test.ok;
      };

    traverseValidation =
      {
        a = 1;
        b = -2;
        c = 0;
      }
      |> Attrs.traverse std.Validation (
        value:
        value
        |> std.Integer.gt 0
        |> std.Bool.branch (std.Validation.Valid value) (
          std.Validation.Invalid [ "bad:${std.Integer.display value}" ]
        )
      )
      |> std.test.eq (std.Validation.Invalid (words "bad:-2 bad:0"));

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
          attrsToScalar.nested = 1;
          derivation = {
            type = "derivation";
            name = "old";
            keep = 1;
          };
          option = std.Option.Some { keep = 1; };
          contract = std.Contract.Attrs { fields.a = std.Integer; };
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
          scalarToAttrs.now = "attrs";
          attrsToScalar = 99;
          derivation = {
            type = "derivation";
            name = "new";
          };
          option = std.Option.None;
          contract = std.Contract.Attrs { fields.b = std.String; };
          lazyOverridden = "safe";
        };
        merged = base |> Attrs.combineRecursive overrides;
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
          std.object {
            nested = {
              base-.a = 1;
              b = 2;
              __hidden = 99;
            };
          }
          |> Attrs.combineRecursive (
            std.object {
              nested = {
                b = 20;
                c = 3;
              };
            }
          )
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
      |> Attrs.concat
      |> std.test.eq {
        a = 1;
        b = 20;
        c = 30;
      };

    flatMapWithKey =
      {
        a = 1;
        b = 2;
      }
      |> Attrs.flatMapWithKey (
        key: value: {
          "${key}" = value;
          "${key}2" = value |> std.Integer.mul 2;
        }
      )
      |> std.test.eq {
        a = 1;
        a2 = 2;
        b = 2;
        b2 = 4;
      };

    combineWith =
      {
        a = 1;
        b = 2;
      }
      |>
        Attrs.combineWith
          (
            _: left: right:
            left + right
          )
          {
            b = 10;
            c = 3;
          }
      |> std.test.eq {
        a = 1;
        b = 12;
        c = 3;
      };

    difference =
      {
        a = 1;
        b = 2;
        c = 3;
      }
      |> Attrs.difference { b = 99; }
      |> std.test.eq {
        a = 1;
        c = 3;
      };

    updatePathPresent =
      { a.b = 5; } |> Attrs.updatePath (words "a b") (std.Integer.add 1) |> std.test.eq { a.b = 6; };
    updatePathMissing =
      {
        a.b = 5;
      }
      |> Attrs.updatePath (words "a missing") (std.Integer.add 1)
      |> std.test.eq { a.b = 5; };
    updatePathBangMissingThrows =
      { a.b = 5; } |> Attrs.updatePath' (words "a missing") (std.Integer.add 1) |> std.test.throws;

    mapRecursiveWithPath =
      {
        a = {
          x = 1;
          opt = std.Option.Some 2;
        };
        b = 3;
      }
      |> Attrs.mapRecursiveWithPath (
        path: value: "${std.Path.display path}=${std.Contract.describe value}"
      )
      |> std.test.eq {
        a = {
          x = "$.a.x=1";
          opt = "$.a.opt=std.Option.Some<2>";
        };
        b = "$.b=3";
      };

    filterKeys =
      {
        a = 1;
        b = 2;
      }
      |> Attrs.filterKeys (std.cmp.eq "a")
      |> std.test.eq { a = 1; };
    keyOf =
      {
        a = 1;
        b = 2;
      }
      |> Attrs.keyOf 2
      |> std.test.eq (std.Option.Some "b");

    flattenAndUnflattenPaths =
      let
        nested = {
          a = {
            b = 3;
            c = 4;
          };
          d = 5;
        };
      in
      {
        flatten =
          nested
          |> Attrs.flattenPaths
          |> std.test.eq [
            {
              path = words "a b";
              value = 3;
            }
            {
              path = words "a c";
              value = 4;
            }
            {
              path = [ "d" ];
              value = 5;
            }
          ];
        roundtrip =
          nested
          |> Attrs.flattenPaths
          |> Attrs.unflattenPaths
          |> std.test.eq nested;
        foldRecursive = nested |> Attrs.foldRecursive 0 std.Integer.add |> std.test.eq 12;
        filterRecursive =
          nested
          |> Attrs.filterRecursive std.Integer.isOdd
          |> std.test.eq {
            a.b = 3;
            d = 5;
          };
        filterRecursivePrunesEmpty =
          {
            a.b = 2;
            c = 3;
          }
          |> Attrs.filterRecursive std.Integer.isOdd
          |> std.test.eq { c = 3; };
      };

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
      |> Attrs.concatWith (_: std.Integer.sum)
      |> std.test.eq {
        a = 1;
        b = 5;
        c = 4;
      };

    selfObjectProjectsRegularSlots =
      let
        sample = std.object {
          base-.a = 1;
          b = 2;
          __hidden = 99;
        };
        updated = sample |> Attrs.set "c" 3;
        removed = sample |> Attrs.remove "a";
      in
      (sample |> Attrs.keys) == words "a b"
      && (sample |> Attrs.values) == nums "1 2"
      && (sample |> Attrs.containsKey "a")
      && !(sample |> Attrs.containsKey "__metadata")
      && !(sample |> Attrs.containsKey "__hidden")
      && !(sample |> Attrs.containsKey "base-")
      &&
        (sample |> Attrs.map (std.Integer.mul 10)) == {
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
      && (raw |> Attrs.keys) == words "__hidden __metadata base-"
      && (raw |> Attrs.containsKey "__metadata")
      && (raw |> Attrs.containsKey "__hidden")
      && (raw |> Attrs.containsKey "base-")
      |> std.test.ok;
  };
}
<| { }
