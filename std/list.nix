{ std, ... }:
{
  std.List =
    std.doc ''
      List type (`Reducible`, `Chainable`, `Filterable`, `Traversable`, callable as `std.List T`) and pipe-last list operations.
    ''
    <| std.object (
      { self, std, ... }:
      let
        firstMismatch =
          pred: xs:
          xs
          |> self.enumerate
          |> self.find ({ value, ... }: pred value |> std.Bool.not)
          |> std.Option.map ({ index, ... }: index);
        ltCmp = a: b: a |> std.cmp.lt b;
      in
      std.test.suite {
        reducible- = std.test.specOf std.Reducible;
        chainable- = std.test.specOf std.Chainable;
        filterable- = std.test.specOf std.Filterable;
        traversable- = std.test.specOf std.Traversable;

        target = self;
        values = [
          [ ]
          [ 1 ]
          [
            2
            3
          ]
        ];
        x = 3;
        f = std.Int.add 1;
        g = std.Int.mul 2;
        pred = std.Int.gt 1;
        u = [
          (std.Int.add 1)
          (std.Int.mul 2)
        ];
        v = [ (std.Int.sub 3) ];
        bindF = x: [
          x
          (x |> std.Int.add 1)
        ];
        bindG = x: [ (x |> std.Int.mul 10) ];

        cases = {
          dualReducible = {
            reducible- = std.test.specOf std.Reducible;
            target = self.Dual;
            values = [
              [ ]
              [ 1 ]
              [
                2
                3
              ]
            ];
          };
          unfoldCountdown =
            (
              3
              |> self.unfold (
                n:
                (n > 0)
                |> std.Bool.thenSome {
                  value = n;
                  next = n - 1;
                }
              )
            )
            |> std.test.eq [
              3
              2
              1
            ];
          parameterizedType =
            let
              ListInt = self std.Int;
            in
            (
              [
                3
                1
                2
              ]
              |> ListInt.sort
            )
            |> std.test.eq [
              1
              2
              3
            ];
          traverseOption =
            (
              [
                1
                2
                3
              ]
              |> self.traverse std.Option (x: std.Option.Some (x * 2))
            )
            |> std.test.eq (
              std.Option.Some [
                2
                4
                6
              ]
            );
          traverseValidation =
            let
              V = std.Validation;
              checkPos = x: if x > 0 then V.Valid x else V.Invalid [ "non-pos:${toString x}" ];
            in
            (
              [
                1
                (-2)
                3
                0
              ]
              |> self.traverse V checkPos
            )
            |> std.test.eq (
              V.Invalid [
                "non-pos:-2"
                "non-pos:0"
              ]
            );
          slicing =
            (
              [
                0
                1
                2
                3
                4
              ]
              |> self.slice 1 4
            )
            |> std.test.eq [
              1
              2
              3
            ];
          takeDropWhile =
            (
              [
                1
                2
                5
                2
              ]
              |> self.takeWhile (x: x < 4)
            )
            |> std.test.eq [
              1
              2
            ];
          dedup =
            (
              [
                1
                1
                2
                2
                2
                1
              ]
              |> self.dedup
            )
            |> std.test.eq [
              1
              2
              1
            ];
          uniqueBy =
            (
              [
                {
                  k = 1;
                  v = "a";
                }
                {
                  k = 2;
                  v = "b";
                }
                {
                  k = 1;
                  v = "c";
                }
              ]
              |> self.uniqueBy (std.Int |> std.Equatable.by (x: x.k)).eq
              |> self.map (x: x.v)
            )
            |> std.test.eq [
              "a"
              "b"
            ];
          chunk =
            (
              [
                1
                2
                3
                4
                5
              ]
              |> self.chunk 2
            )
            |> std.test.eq [
              [
                1
                2
              ]
              [
                3
                4
              ]
              [ 5 ]
            ];
          pushFrontBack =
            ([ 2 ] |> self.pushFront 1 |> self.pushBack 3)
            |> std.test.eq [
              1
              2
              3
            ];
          window =
            (
              [
                1
                2
                3
                4
              ]
              |> self.window 2
            )
            |> std.test.eq [
              [
                1
                2
              ]
              [
                2
                3
              ]
              [
                3
                4
              ]
            ];
          zipUnzip =
            (
              [
                1
                2
              ]
              |> self.zip [
                "a"
                "b"
              ]
              |> self.unzip
            )
            |> std.test.eq {
              fst = [
                1
                2
              ];
              snd = [
                "a"
                "b"
              ];
            };
        };
      }
      <| (
        std.Value.Parameterized (L: L std.Any) (type: std.Value.List { tail = type; })
        // {
          reducible- = std.Reducible;
          chainable- = std.Chainable;
          filterable- = std.Filterable;
          traversable- = std.Traversable;

          NonEmpty =
            std.doc "Non-empty list value schema (`[ T, ...T ]`)."
            <| (
              elem:
              std.Value.List {
                elems = [ elem ];
                tail = elem;
              }
            );

          append = ys: xs: xs ++ ys;
          isEmpty = xs: self.length xs |> std.Int.eq 0;
          head = self.get 0;
          tail = xs: xs |> std.Option.takeIfNot self.isEmpty |> std.Option.map (self.drop 1);

          unfold =
            std.doc
              "Builds a list from an initial `seed` using `step : s -> Option { value; next; }` (dual of `List.fold`)."
              (
                step:
                std.Function.fix (
                  go: seed:
                  step seed
                  |> std.Option.match {
                    Some = { value, next }: [ value ] |> self.append (go next);
                    None = std.Function.const self.empty;
                  }
                )
              );

          repeat = n: x: self.generate (std.Function.const x) (n |> std.Int.max 0);

          get =
            index: xs:
            ((index |> std.Int.gte 0) |> std.Bool.and (index |> std.Int.lt (self.length xs)))
            |> std.Bool.thenSome (builtins.elemAt xs index);

          enumerate =
            xs:
            self.generate (index: {
              inherit index;
              value = xs |> self.get' index;
            })
            <| self.length xs;

          findMap = f: self.fold std.Option.None (acc: x: acc |> std.Option.or (f x));
          find = pred: self.findMap (std.Option.takeIf pred);

          reverse =
            xs:
            let
              len = self.length xs;
              lastIndex = len |> std.Int.sub 1;
            in
            self.generate (i: xs |> self.get' (lastIndex |> std.Int.sub i)) len;

          traverse =
            A: f:
            self.fold (A.pure self.empty) (
              acc: x: A.pure (xs: v: xs |> self.append [ v ]) |> A.apply acc |> A.apply (f x)
            );

          sortBy = std.doc "Sorts a list using a strict `<` comparator (`a: b: Bool`)." builtins.sort;
          sort = std.doc "Sorts a list in ascending order using `<`." (self.sortBy ltCmp);

          last = xs: xs |> self.get (self.length xs |> std.Int.sub 1);
          last' = xs: xs |> self.last |> std.Option.expect' "List.last': empty list";

          get' =
            index: xs:
            xs |> self.get index |> std.Option.expect' "List.get': index ${toString index} out of bounds";

          findMap' = f: xs: xs |> self.findMap f |> std.Option.expect' "List.findMap': no matching element";
          find' = pred: xs: xs |> self.find pred |> std.Option.expect' "List.find': no matching element";

          zipWith =
            f: ys: xs:
            self.generate (i: f (xs |> self.get' i) (ys |> self.get' i)) (
              std.Int.min (self.length xs) (self.length ys)
            );

          zip = self.zipWith (fst: snd: { inherit fst snd; });

          unzip =
            std.doc "Splits a list of `{ fst; snd; }` pairs into `{ fst; snd; }` lists (dual of `List.zip`)."
              (pairs: {
                fst = pairs |> self.map ({ fst, ... }: fst);
                snd = pairs |> self.map ({ snd, ... }: snd);
              });

          slice =
            start: end: xs:
            let
              lo = start |> std.Int.clamp 0 (self.length xs);
              hi = end |> std.Int.clamp lo (self.length xs);
            in
            self.generate (i: xs |> self.get' (lo |> std.Int.add i)) (hi |> std.Int.sub lo);

          take = n: self.slice 0 n;
          drop = n: xs: xs |> self.slice n (self.length xs);

          init =
            xs:
            xs
            |> std.Option.takeIfNot self.isEmpty
            |> std.Option.map (self.slice 0 (self.length xs |> std.Int.sub 1));
          init' = xs: xs |> self.init |> std.Option.expect' "List.init': empty list";

          takeWhile = pred: xs: xs |> firstMismatch pred |> std.Option.mapOr xs (stop: xs |> self.take stop);
          dropWhile =
            pred: xs: xs |> firstMismatch pred |> std.Option.mapOr self.empty (stop: xs |> self.drop stop);

          range =
            start: end: self.generate (i: start |> std.Int.add i) ((end |> std.Int.sub start) |> std.Int.max 0);

          pushFront = x: xs: [ x ] |> self.append xs;
          pushBack = x: self.append [ x ];

          update =
            index: f: xs:
            self.generate (i: xs |> self.get' i |> std.Function.applyIf (i |> std.Int.eq index) f) (
              self.length xs
            );

          update' =
            index: f: xs:
            xs
            |> self.update index f
            |> std.kernel.throwIf (
              (index |> std.Int.lt 0) |> std.Bool.or (index |> std.Int.gte (self.length xs))
            ) "List.update': index ${toString index} out of bounds";

          groupBy =
            key:
            self.fold std.Attrs.empty (
              acc: x:
              let
                k = key x;
                existing = acc |> std.Attrs.get k |> std.Option.unwrapOr self.empty;
              in
              acc |> std.Attrs.upsert k (existing |> self.append [ x ])
            );
          isSortedBy =
            std.doc
              "Returns whether `xs` is sorted under strict `<` comparator `lt` (no adjacent pair has `lt b a`)."
              (
                lt: xs:
                xs
                |> self.tail
                |> std.Option.mapOr true (
                  t: xs |> self.zip t |> self.all ({ fst, snd }: lt snd fst |> std.Bool.not)
                )
              );
          isSorted = std.doc "Returns whether `xs` is sorted in ascending order." (self.isSortedBy ltCmp);

          minBy' = lt: xs: xs |> self.minBy lt |> std.Option.expect' "List.minBy': empty list";
          min' = xs: xs |> self.min |> std.Option.expect' "List.min': empty list";

          maxBy = std.doc "Returns the first maximum element under strict `<` comparator `lt` as `Option`." (
            lt: xs:
            xs
            |> self.head
            |> std.Option.map (
              first: xs |> self.tail' |> self.fold first (acc: x: lt acc x |> std.Bool.branch x acc)
            )
          );
          maxBy' = lt: xs: xs |> self.maxBy lt |> std.Option.expect' "List.maxBy': empty list";
          max = std.doc "Returns the maximum element using `<` as `Option`." (self.maxBy ltCmp);
          max' = xs: xs |> self.max |> std.Option.expect' "List.max': empty list";

          dedupBy =
            std.doc
              "Removes consecutive duplicate elements where `eq prev cur` is true, keeping the first of each run."
              (
                eq: xs:
                xs
                |> self.head
                |> std.Option.mapOr self.empty (
                  first:
                  (
                    xs
                    |> self.tail'
                    |>
                      self.fold
                        {
                          prev = first;
                          out = [ first ];
                        }
                        (
                          acc: x:
                          acc
                          |> std.Function.applyIfNot (eq acc.prev x) (a: {
                            prev = x;
                            out = a.out |> self.append [ x ];
                          })
                        )
                  ).out
                )
              );
          dedup = std.doc "Removes consecutive equal elements (`==`), keeping the first of each run." (
            self.dedupBy std.cmp.eq
          );

          uniqueBy =
            std.doc
              "Removes duplicate elements anywhere in the list where `eq a b` is true, keeping first occurrences."
              (
                eq:
                self.fold self.empty (
                  acc: x: acc |> std.Function.applyIfNot (acc |> self.any (y: eq y x)) (self.append [ x ])
                )
              );

          count = pred: self.fold 0 (c: x: c |> std.Function.applyIf (pred x) (std.Int.add 1));

          intersperse =
            sep:
            std.Function.applyIfNotBy (xs: self.length xs |> std.Int.lte 1) (
              xs:
              xs
              |> self.flatMap (x: [
                sep
                x
              ])
              |> self.tail'
            );

          chunk =
            size: xs:
            (size |> std.Int.lte 0)
            |> std.Bool.branch self.empty (
              self.generate (
                i: xs |> self.slice (i |> std.Int.mul size) ((i |> std.Int.add 1) |> std.Int.mul size)
              ) ((self.length xs |> std.Int.add size |> std.Int.sub 1) |> std.Int.div' size)
            );

          chunk' =
            size: xs:
            xs |> self.chunk size |> std.kernel.throwIf (size |> std.Int.lte 0) "List.chunk': size must be > 0";

          window =
            size: xs:
            ((size |> std.Int.lte 0) |> std.Bool.or (self.length xs |> std.Int.lt size))
            |> std.Bool.branch self.empty (
              self.generate (i: xs |> self.slice i (i |> std.Int.add size)) (
                self.length xs |> std.Int.sub size |> std.Int.add 1
              )
            );

          window' =
            size: xs:
            xs
            |> self.window size
            |> std.kernel.throwIf (size |> std.Int.lte 0) "List.window': size must be > 0";
        }
      )
    );
}
