{ std, ... }:
{
  std.Attrs =
    std.doc ''
      Attribute set type (`Monoid`, callable as `std.Attrs V`, plus `Values` `Traversable`) and pipe-last attrs operations.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = {
          monoid = std.Monoid.laws self [
            { }
            { a = 1; }
            {
              a = 2;
              b = 3;
            }
          ];
          valuesFunctor = std.Functor.laws self.Values {
            values = [
              { }
              {
                a = 1;
                b = 2;
              }
            ];
            f = x: x + 1;
            g = x: x * 2;
          };
          valuesFoldable = std.Foldable.laws self.Values {
            values = [
              { }
              {
                a = 1;
                b = 2;
              }
            ];
            f = x: x * 10;
          };
          valuesTraversable = std.Traversable.laws self.Values {
            values = [
              { }
              {
                a = 1;
                b = 2;
              }
            ];
          };
        };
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
      }
      <| {
        monoid- = std.Monoid.Trait;

        append = self.merge;

        select = keys: attrs: attrs |> self.intersect (keys |> self.fromKeys (std.trivial.const null));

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

        containsPath = path: attrs: attrs |> self.getPath path |> std.Type.memberOf std.Option.Some;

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
                      base = if cur |> std.Type.memberOf self then cur else self.empty;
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

        mapValues = std.doc "Maps a function over attrset values (`attrs |> Attrs.mapValues f`)." (
          f: builtins.mapAttrs (_: f)
        );

        mapEntries =
          f: attrs:
          attrs
          |> self.map f
          |> self.values
          |> self.fromEntries;

        Values =
          std.doc "Value-focused `Functor`, `Foldable`, and `Traversable` dictionary for attrsets (like Haskell's `Map k`)."
          <| std.object (
            { std, ... }:
            {
              traversable- = std.Traversable.Trait;

              map = self.mapValues;
              fold =
                init: f: attrs:
                attrs |> self.values |> std.List.fold init f;
              traverse =
                A: f: attrs:
                attrs
                |> self.entries
                |> std.List.fold (A.pure self.empty) (
                  acc:
                  { name, value }:
                  A.pure (m: v: m // { ${name} = v; }) |> A.ap acc |> A.ap (f value)
                );
            }
          );
      }
    );
}
