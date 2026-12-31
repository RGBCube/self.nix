{ std }:
std.document ''
  List type (`Reducible`, `Chainable`, `Filterable`, `IndexedTraversable`, callable as `std.List Element`) and pipe-last list operations.
''
<| std.define (
  self:
  let
    firstMismatch =
      pred: list:
      list
      |> self.itoList
      |> self.find ({ value, ... }: pred value |> std.Bool.not)
      |> std.Option.map ({ index, ... }: index);
    compareLess = left: right: left |> std.cmp.lt right;
  in
  std.test.suite {
    reducible- = std.test.spec.of' std.Reducible;
    chainable- = std.test.spec.of' std.Chainable;
    filterable- = std.test.spec.of' std.Filterable;
    traversable- = std.test.spec.of' std.IndexedTraversable;

    target = self;
    values = [
      [ ]
      [ 1 ]
      [
        2
        3
      ]
    ];
    sample = 3;
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
    pred = std.Integer.gt 1;
    lifted1 = [
      (std.Integer.add 1)
      (std.Integer.mul 2)
    ];
    lifted2 = [ (std.Integer.sub 3) ];
    bind1 = value: [
      value
      (value |> std.Integer.add 1)
    ];
    bind2 = value: [ (value |> std.Integer.mul 10) ];

    cases = {
      dualReducible = {
        reducible- = std.test.spec.of' std.Reducible;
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
      reduceNonEmpty =
        [
          1
          2
          3
        ]
        |> self.reduce (acc: value: acc |> std.Integer.add value)
        |> std.test.eq (std.Option.Some 6);
      reduceEmpty =
        [ ] |> self.reduce (acc: value: acc |> std.Integer.add value) |> std.test.eq std.Option.None;
      unfoldCountdown =
        3
        |> self.unfold (
          count:
          count
          |> std.Integer.gt 0
          |> std.Bool.thenSome {
            value = count;
            next = count |> std.Integer.sub 1;
          }
        )
        |> std.test.eq [
          3
          2
          1
        ];
      parameterizedType =
        let
          ListInteger = self std.Integer;
        in
        [
          3
          1
          2
        ]
        |> ListInteger.sort
        |> std.test.eq [
          1
          2
          3
        ];
      traverseOption =
        [
          1
          2
          3
        ]
        |> self.traverse std.Option (value: std.Option.Some (value |> std.Integer.mul 2))
        |> std.test.eq (
          std.Option.Some [
            2
            4
            6
          ]
        );
      traverseValidation =
        let
          checkPositive =
            value:
            value
            |> std.Integer.gt 0
            |> std.Bool.branch (std.Validation.Valid value) (
              std.Validation.Invalid [ "non-pos:${std.Integer.display value}" ]
            );
        in
        [
          1
          (-2)
          3
          0
        ]
        |> self.traverse std.Validation checkPositive
        |> std.test.eq (
          std.Validation.Invalid [
            "non-pos:-2"
            "non-pos:0"
          ]
        );
      slicing =
        [
          0
          1
          2
          3
          4
        ]
        |> self.slice 1 4
        |> std.test.eq [
          1
          2
          3
        ];
      takeDropWhile =
        [
          1
          2
          5
          2
        ]
        |> self.takeWhile (std.Integer.lt 4)
        |> std.test.eq [
          1
          2
        ];
      deduplicate =
        [
          1
          1
          2
          2
          2
          1
        ]
        |> self.deduplicate
        |> std.test.eq [
          1
          2
          1
        ];
      uniqueBy =
        [
          {
            key = 1;
            value = "a";
          }
          {
            key = 2;
            value = "b";
          }
          {
            key = 1;
            value = "c";
          }
        ]
        |> self.uniqueBy (std.Integer.by (entry: entry.key)).eq
        |> self.map (entry: entry.value)
        |> std.test.eq [
          "a"
          "b"
        ];
      chunk =
        [
          1
          2
          3
          4
          5
        ]
        |> self.chunk 2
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
        [ 2 ]
        |> self.pushFront 1
        |> self.pushBack 3
        |> std.test.eq [
          1
          2
          3
        ];
      window =
        [
          1
          2
          3
          4
        ]
        |> self.window 2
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
        [
          1
          2
        ]
        |> self.zip [
          "a"
          "b"
        ]
        |> self.unzip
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
      groupByKeys =
        [
          {
            kind = "a";
            value = 1;
          }
          {
            kind = "b";
            value = 2;
          }
          {
            kind = "a";
            value = 3;
          }
        ]
        |> self.groupBy ({ kind, ... }: kind)
        |> std.Attrs.map (self.map ({ value, ... }: value))
        |> std.test.eq {
          a = [
            1
            3
          ];
          b = [ 2 ];
        };
      closureCyclicGraph =
        let
          graph = {
            a = [
              "b"
              "c"
            ];
            b = [
              "c"
              "d"
            ];
            c = [ "a" ];
            d = [ ];
          };
        in
        [ "a" ]
        |> self.closure (node: graph |> std.Attrs.get node |> std.Option.unwrapOr self.empty)
        |> self.sort
        |> std.test.eq [
          "a"
          "b"
          "c"
          "d"
        ];
      closureByCustomKey =
        [
          {
            id = 1;
            deps = [ 2 ];
          }
        ]
        |> self.closureBy ({ id, ... }: id) (
          { deps, ... }:
          deps
          |> self.map (dep: {
            id = dep;
            deps = dep |> std.Integer.lt 3 |> std.Bool.branch [ (dep + 1) ] [ 1 ];
          })
        )
        |> self.map ({ id, ... }: id)
        |> std.test.eq [
          1
          2
          3
        ];
    };
  }
  <|
    std.Value.Parameterized (List: List std.Any) (type: std.Value.List { tail = type; })
    // {
      reducible- = std.Reducible;
      chainable- = std.Chainable;
      filterable- = std.Filterable;
      traversable- = std.IndexedTraversable;

      NonEmpty =
        std.document "Non-empty list value schema (`[ T, ...T ]`, callable as `std.List.NonEmpty Element`), implementing `Combinable`, `Chainable`, `IndexedTraversable`, with total `head`, `tail`, `last`, `init`, `reduce`, `minBy`, `min`, `maxBy`, `max`."
        <| std.define (
          nonEmptySelf:
          std.test.suite {
            combinable- = std.test.spec.of' std.Combinable;
            chainable- = std.test.spec.of' std.Chainable;
            traversable- = std.test.spec.of' std.IndexedTraversable;

            target = nonEmptySelf;
            values = [
              [ 1 ]
              [
                2
                3
              ]
            ];
            sample = 3;
            fn1 = std.Integer.add 1;
            fn2 = std.Integer.mul 2;
            lifted1 = [
              (std.Integer.add 1)
              (std.Integer.mul 2)
            ];
            lifted2 = [ (std.Integer.sub 3) ];
            bind1 = value: [
              value
              (value |> std.Integer.add 1)
            ];
            bind2 = value: [ (value |> std.Integer.mul 10) ];

            cases = {
              fromList =
                ([ ] |> nonEmptySelf.fromList) == std.Option.None
                &&
                  (
                    [
                      1
                      2
                    ]
                    |> nonEmptySelf.fromList
                  ) == std.Option.Some [
                    1
                    2
                  ]
                |> std.test.ok;
              totalOps =
                let
                  sample = [
                    3
                    1
                    2
                  ];
                in
                (sample |> nonEmptySelf.head) == 3
                &&
                  (sample |> nonEmptySelf.tail) == [
                    1
                    2
                  ]
                && (sample |> nonEmptySelf.last) == 2
                &&
                  (sample |> nonEmptySelf.init) == [
                    3
                    1
                  ]
                && (sample |> nonEmptySelf.reduce std.Integer.add) == 6
                &&
                  (
                    [
                      "a"
                      "b"
                      "c"
                    ]
                    |> nonEmptySelf.reduce (acc: item: "${acc}-${item}")
                  ) == "a-b-c"
                && (sample |> nonEmptySelf.min) == 1
                && (sample |> nonEmptySelf.max) == 3
                |> std.test.ok;
              fitsSchema =
                ([ 1 ] |> std.Value.lte nonEmptySelf)
                && !([ ] |> std.Value.lte nonEmptySelf)
                && (nonEmptySelf std.Integer |> std.Value.lte (self std.Integer))
                |> std.test.ok;
            };
          }
          <|
            std.Value.Parameterized (NonEmpty: NonEmpty std.Any) (
              element:
              std.Value.List {
                elements = [ element ];
                tail = element;
              }
            )
            // {
              combinable- = std.Combinable;
              chainable- = std.Chainable;
              traversable- = std.IndexedTraversable;

              fromList = std.Option.takeIfNot self.isEmpty;

              inherit (self)
                combine
                pure
                map
                flatMap
                fold
                itraverse
                ;

              head = self.head';
              tail = self.tail';
              last = self.last';
              init = self.init';
              reduce =
                std.document
                  "Reduces a non-empty list left-to-right using its first element as the initial accumulator."
                  (fn: list: list |> nonEmptySelf.tail |> self.fold (nonEmptySelf.head list) fn);
              minBy = lt: nonEmptySelf.reduce (best: item: lt item best |> std.Bool.branch item best);
              min = nonEmptySelf.minBy compareLess;
              maxBy = lt: nonEmptySelf.reduce (best: item: lt best item |> std.Bool.branch item best);
              max = nonEmptySelf.maxBy compareLess;
            }
        );

      all = std.__builtins.all;
      any = std.__builtins.any;
      filter = std.__builtins.filter;
      flatMap = std.__builtins.concatMap;
      generate = std.__builtins.genList;
      length = std.__builtins.length;
      map = std.__builtins.map;

      empty = [ ];
      combine = right: left: left ++ right;
      append = self.combine;
      pure = value: [ value ];
      isEmpty = list: self.length list |> std.Integer.eq 0;

      head = self.get 0;
      head' = list: list |> self.head |> std.Option.expect' "std.List.head': empty list";
      tail = list: list |> std.Option.takeIfNot self.isEmpty |> std.Option.map (self.drop 1);
      tail' = list: list |> self.tail |> std.Option.expect' "std.List.tail': empty list";

      contains = std.__builtins.elem;
      flatten = std.__builtins.concatLists;
      filterMap = fn: self.flatMap (item: fn item |> std.Option.toList);

      fold =
        init: fn: list:
        std.__builtins.foldl' fn init list |> std.seq init;

      reduce =
        std.document
          "Reduces a list left-to-right using its first element as the initial accumulator, returning `Option`."
          (fn: list: list |> self.NonEmpty.fromList |> std.Option.map (self.NonEmpty.reduce fn));

      partition =
        pred: list:
        std.__builtins.partition pred list
        |> (
          { right, wrong }:
          {
            matched = right;
            rest = wrong;
          }
        );

      unique = self.fold self.empty (
        acc: item: acc |> self.contains item |> std.Bool.branch acc (acc |> self.append [ item ])
      );

      minBy =
        std.document "Returns the first minimum element under strict `<` comparator `lt` as `Option`."
          (lt: self.reduce (best: item: lt item best |> std.Bool.branch item best));
      min = std.document "Returns the minimum element using `<` as `Option`." (self.minBy compareLess);

      unfold =
        std.document
          "Builds a list from an initial `seed` using `step : state -> Option { value; next; }` (dual of `std.List.fold`)."
          (
            step:
            std.Function.fix (
              recurse: seed:
              step seed
              |> std.Option.match {
                Some = { value, next }: [ value ] |> self.append (recurse next);
                None = std.Function.const self.empty;
              }
            )
          );

      closureBy =
        std.document
          "Computes the transitive closure from `starts` via `next : item -> List item`, deduplicating by comparable key `keyOf : item -> Key` (backed by `builtins.genericClosure`)."
          (
            keyOf: next: starts:
            let
              wrap = value: {
                key = keyOf value;
                inherit value;
              };
            in
            std.__builtins.genericClosure {
              startSet = starts |> self.map wrap;
              operator = { value, ... }: next value |> self.map wrap;
            }
            |> self.map ({ value, ... }: value)
          );

      closure = std.document "Computes the transitive closure from `starts` via `next : item -> List item`, deduplicating comparable items directly." (
        self.closureBy std.Function.id
      );

      repeat = count: value: self.generate (std.Function.const value) (count |> std.Integer.max 0);

      get =
        index: list:
        index
        |> std.Integer.gte 0
        |> std.Bool.and (index |> std.Integer.lt (self.length list))
        |> std.Bool.thenSome (std.__builtins.elemAt list index);

      itoList =
        list:
        self.generate (index: {
          inherit index;
          value = list |> self.get' index;
        })
        <| self.length list;

      enumerate = self.itoList;

      findMap = fn: self.fold std.Option.None (acc: item: acc |> std.Option.or (fn item));
      find = pred: self.findMap (std.Option.takeIf pred);

      reverse =
        list:
        let
          length = self.length list;
          lastIndex = length |> std.Integer.sub 1;
        in
        self.generate (index: list |> self.get' (lastIndex |> std.Integer.sub index)) length;

      itraverse =
        applicable: transform: list:
        list
        |> self.itoList
        |> self.fold (applicable.pure self.empty) (
          acc:
          { index, value }:
          applicable.pure (output: updated: output |> self.append [ updated ])
          |> applicable.apply acc
          |> applicable.apply (transform index value)
        );

      sortBy = std.document "Sorts a list using a strict `<` comparator (`left: right: Bool`)." std.__builtins.sort;
      sort = std.document "Sorts a list in ascending order using `<`." (self.sortBy compareLess);

      last = list: list |> self.get (self.length list |> std.Integer.sub 1);
      last' = list: list |> self.last |> std.Option.expect' "std.List.last': empty list";

      get' =
        index: list:
        list
        |> self.get index
        |> std.Option.expect' "std.List.get': index ${std.Integer.display index} out of bounds";

      findMap' =
        fn: list: list |> self.findMap fn |> std.Option.expect' "std.List.findMap': no matching element";
      find' =
        pred: list: list |> self.find pred |> std.Option.expect' "std.List.find': no matching element";

      zipWith =
        fn: right: left:
        self.generate (index: fn (left |> self.get' index) (right |> self.get' index)) (
          std.Integer.min (self.length left) (self.length right)
        );

      zip = self.zipWith (fst: snd: { inherit fst snd; });

      unzip =
        std.document
          "Splits a list of `{ fst; snd; }` pairs into `{ fst; snd; }` lists (dual of `std.List.zip`)."
          (pairs: {
            fst = pairs |> self.map ({ fst, ... }: fst);
            snd = pairs |> self.map ({ snd, ... }: snd);
          });

      slice =
        start: end: list:
        let
          lo = start |> std.Integer.clamp 0 (self.length list);
          hi = end |> std.Integer.clamp lo (self.length list);
        in
        self.generate (index: list |> self.get' (lo |> std.Integer.add index)) (hi |> std.Integer.sub lo);

      take = count: self.slice 0 count;
      drop = count: list: list |> self.slice count (self.length list);

      init =
        list:
        list
        |> std.Option.takeIfNot self.isEmpty
        |> std.Option.map (self.slice 0 (self.length list |> std.Integer.sub 1));
      init' = list: list |> self.init |> std.Option.expect' "std.List.init': empty list";

      takeWhile =
        pred: list: list |> firstMismatch pred |> std.Option.mapOr list (stop: list |> self.take stop);
      dropWhile =
        pred: list:
        list |> firstMismatch pred |> std.Option.mapOr self.empty (stop: list |> self.drop stop);

      range =
        start: end:
        self.generate (index: start |> std.Integer.add index) (
          end |> std.Integer.sub start |> std.Integer.max 0
        );

      pushFront = value: list: [ value ] |> self.append list;
      pushBack = value: self.append [ value ];

      update =
        index: fn: list:
        self.generate (
          currIndex:
          list |> self.get' currIndex |> std.Function.applyIf (currIndex |> std.Integer.eq index) fn
        ) (self.length list);

      update' =
        index: fn: list:
        list
        |> self.update index fn
        |> std.throwIf (
          index |> std.Integer.lt 0 |> std.Bool.or (index |> std.Integer.gte (self.length list))
        ) "std.List.update': index ${std.Integer.display index} out of bounds";

      groupBy = std.document "Groups elements into an attrset of lists keyed by `key : item -> String`." std.__builtins.groupBy;
      isSortedBy =
        std.document
          "Returns whether `list` is sorted under strict `<` comparator `lt` (no adjacent pair has `lt right left`)."
          (
            lt: list:
            list
            |> self.tail
            |> std.Option.mapOr true (
              tailList: list |> self.zip tailList |> self.all ({ fst, snd }: lt snd fst |> std.Bool.not)
            )
          );
      isSorted = std.document "Returns whether `list` is sorted in ascending order." (
        self.isSortedBy compareLess
      );

      minBy' = lt: list: list |> self.minBy lt |> std.Option.expect' "std.List.minBy': empty list";
      min' = list: list |> self.min |> std.Option.expect' "std.List.min': empty list";

      maxBy =
        std.document "Returns the first maximum element under strict `<` comparator `lt` as `Option`."
          (lt: self.reduce (best: item: lt best item |> std.Bool.branch item best));
      maxBy' = lt: list: list |> self.maxBy lt |> std.Option.expect' "std.List.maxBy': empty list";
      max = std.document "Returns the maximum element using `<` as `Option`." (self.maxBy compareLess);
      max' = list: list |> self.max |> std.Option.expect' "std.List.max': empty list";

      deduplicateBy =
        std.document
          "Removes consecutive duplicate elements where `eq prev curr` is true, keeping the first of each run."
          (
            eq: list:
            list
            |> self.head
            |> std.Option.mapOr self.empty (
              first:
              (
                list
                |> self.tail'
                |>
                  self.fold
                    {
                      prev = first;
                      out = [ first ];
                    }
                    (
                      acc: item:
                      acc
                      |> std.Function.applyIfNot (eq acc.prev item) (state: {
                        prev = item;
                        out = state.out |> self.append [ item ];
                      })
                    )
              ).out
            )
          );
      deduplicate = std.document "Removes consecutive equal elements (`==`), keeping the first of each run." (
        self.deduplicateBy std.cmp.eq
      );

      uniqueBy =
        std.document
          "Removes duplicate elements anywhere in the list where `eq left right` is true, keeping first occurrences."
          (
            eq:
            self.fold self.empty (
              acc: item:
              acc |> std.Function.applyIfNot (acc |> self.any (seen: eq seen item)) (self.append [ item ])
            )
          );

      count = pred: self.fold 0 (acc: item: acc |> std.Function.applyIf (pred item) (std.Integer.add 1));

      intersperse =
        separator:
        std.Function.applyIfNotBy (list: self.length list |> std.Integer.lte 1) (
          list:
          list
          |> self.flatMap (item: [
            separator
            item
          ])
          |> self.tail'
        );

      chunk =
        size: list:
        size
        |> std.Integer.lte 0
        |> std.Bool.branch self.empty (
          self.generate
            (
              index:
              list
              |> self.slice (index |> std.Integer.mul size) (index |> std.Integer.add 1 |> std.Integer.mul size)
            )
            (
              self.length list
              |> std.Integer.add size
              |> std.Integer.sub 1
              |> std.Integer.div' size
            )
        );

      chunk' = std.Function.of std.Integer.Positive std.Function self.chunk;

      window =
        size: list:
        size
        |> std.Integer.lte 0
        |> std.Bool.or (self.length list |> std.Integer.lt size)
        |> std.Bool.branch self.empty (
          self.generate (index: list |> self.slice index (index |> std.Integer.add size)) (
            self.length list |> std.Integer.sub size |> std.Integer.add 1
          )
        );

      window' = std.Function.of std.Integer.Positive std.Function self.window;
    }
)
