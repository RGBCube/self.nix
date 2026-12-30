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
std.document ''
  List type (`Reducible`, `Chainable`, `Filterable`, `Traversable`, callable as `std.List T`) and pipe-last list operations.
''
<| std.test.suite {
  reducible- = (std.metadataOf std.Reducible).std.test.spec;
  chainable- = (std.metadataOf std.Chainable).std.test.spec;
  filterable- = (std.metadataOf std.Filterable).std.test.spec;
  traversable- = (std.metadataOf std.IndexedTraversable).std.test.spec;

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
  f = std.Integer.add 1;
  g = std.Integer.mul 2;
  pred = std.Integer.gt 1;
  u = [
    (std.Integer.add 1)
    (std.Integer.mul 2)
  ];
  v = [ (std.Integer.sub 3) ];
  bindF = x: [
    x
    (x |> std.Integer.add 1)
  ];
  bindG = x: [ (x |> std.Integer.mul 10) ];

  cases = {
    dualReducible = {
      reducible- = (std.metadataOf std.Reducible).std.test.spec;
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
        ListInt = self std.Integer;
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
        checkPos =
          x: if x > 0 then std.Validation.Valid x else std.Validation.Invalid [ "non-pos:${toString x}" ];
      in
      (
        [
          1
          (-2)
          3
          0
        ]
        |> self.traverse std.Validation checkPos
      )
      |> std.test.eq (
        std.Validation.Invalid [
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
    deduplicate =
      (
        [
          1
          1
          2
          2
          2
          1
        ]
        |> self.deduplicate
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
        |> self.uniqueBy (std.Integer.by (x: x.k)).eq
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
  std.Value.Parameterized (List: List std.Any) (type: std.Value.List { tail = type; })
  // {
    reducible- = std.Reducible;
    chainable- = std.Chainable;
    filterable- = std.Filterable;
    traversable- = std.IndexedTraversable;

    NonEmpty =
      std.document "Non-empty list value schema (`[ T, ...T ]`)."
      <| (
        element:
        std.Value.List {
          elements = [ element ];
          tail = element;
        }
      );

    all = builtins.all;
    any = builtins.any;
    filter = builtins.filter;
    flatMap = builtins.concatMap;
    generate = builtins.genList;
    length = builtins.length;
    map = builtins.map;

    empty = [ ];
    combine = ys: xs: xs ++ ys;
    append = self.combine;
    pure = x: [ x ];
    isEmpty = xs: self.length xs |> std.Integer.eq 0;

    head = self.get 0;
    head' = xs: xs |> self.head |> std.Option.expect' "List.head': empty list";
    tail = xs: xs |> std.Option.takeIfNot self.isEmpty |> std.Option.map (self.drop 1);
    tail' = xs: xs |> self.tail |> std.Option.expect' "List.tail': empty list";

    contains = builtins.elem;
    flatten = builtins.concatLists;
    filterMap = f: self.flatMap (x: f x |> std.Option.toList);

    fold =
      init: f: xs:
      builtins.seq init (builtins.foldl' f init xs);

    partition =
      pred: xs:
      let
        split = builtins.partition pred xs;
      in
      {
        matched = split.right;
        rest = split.wrong;
      };

    unique = self.fold self.empty (
      acc: x: (acc |> self.contains x) |> std.Bool.branch acc (acc |> self.append [ x ])
    );

    minBy =
      std.document "Returns the first minimum element under strict `<` comparator `lt` as `Option`."
        (
          lt: xs:
          xs
          |> self.head
          |> std.Option.map (
            first: xs |> self.tail' |> self.fold first (best: x: lt x best |> std.Bool.branch x best)
          )
        );
    min = std.document "Returns the minimum element using `<` as `Option`." (self.minBy ltCmp);

    unfold =
      std.document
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

    repeat = n: x: self.generate (std.Function.const x) (n |> std.Integer.max 0);

    get =
      index: xs:
      ((index |> std.Integer.gte 0) |> std.Bool.and (index |> std.Integer.lt (self.length xs)))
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
        length = self.length xs;
        lastIndex = length |> std.Integer.sub 1;
      in
      self.generate (index: xs |> self.get' (lastIndex |> std.Integer.sub index)) length;

    traverseWithIndex =
      applicable: transform: elements:
      elements
      |> self.enumerate
      |> self.fold (applicable.pure self.empty) (
        accumulator:
        { index, value }:
        applicable.pure (output: updated: output |> self.append [ updated ])
        |> applicable.apply accumulator
        |> applicable.apply (transform index value)
      );

    sortBy = std.document "Sorts a list using a strict `<` comparator (`a: b: Bool`)." builtins.sort;
    sort = std.document "Sorts a list in ascending order using `<`." (self.sortBy ltCmp);

    last = xs: xs |> self.get (self.length xs |> std.Integer.sub 1);
    last' = xs: xs |> self.last |> std.Option.expect' "List.last': empty list";

    get' =
      index: xs:
      xs |> self.get index |> std.Option.expect' "List.get': index ${toString index} out of bounds";

    findMap' = f: xs: xs |> self.findMap f |> std.Option.expect' "List.findMap': no matching element";
    find' = pred: xs: xs |> self.find pred |> std.Option.expect' "List.find': no matching element";

    zipWith =
      f: ys: xs:
      self.generate (index: f (xs |> self.get' index) (ys |> self.get' index)) (
        std.Integer.min (self.length xs) (self.length ys)
      );

    zip = self.zipWith (fst: snd: { inherit fst snd; });

    unzip =
      std.document
        "Splits a list of `{ fst; snd; }` pairs into `{ fst; snd; }` lists (dual of `List.zip`)."
        (pairs: {
          fst = pairs |> self.map ({ fst, ... }: fst);
          snd = pairs |> self.map ({ snd, ... }: snd);
        });

    slice =
      start: end: xs:
      let
        lo = start |> std.Integer.clamp 0 (self.length xs);
        hi = end |> std.Integer.clamp lo (self.length xs);
      in
      self.generate (index: xs |> self.get' (lo |> std.Integer.add index)) (hi |> std.Integer.sub lo);

    take = n: self.slice 0 n;
    drop = n: xs: xs |> self.slice n (self.length xs);

    init =
      xs:
      xs
      |> std.Option.takeIfNot self.isEmpty
      |> std.Option.map (self.slice 0 (self.length xs |> std.Integer.sub 1));
    init' = xs: xs |> self.init |> std.Option.expect' "List.init': empty list";

    takeWhile = pred: xs: xs |> firstMismatch pred |> std.Option.mapOr xs (stop: xs |> self.take stop);
    dropWhile =
      pred: xs: xs |> firstMismatch pred |> std.Option.mapOr self.empty (stop: xs |> self.drop stop);

    range =
      start: end:
      self.generate (index: start |> std.Integer.add index) (
        (end |> std.Integer.sub start) |> std.Integer.max 0
      );

    pushFront = x: xs: [ x ] |> self.append xs;
    pushBack = x: self.append [ x ];

    update =
      index: f: xs:
      self.generate (
        currIndex: xs |> self.get' currIndex |> std.Function.applyIf (currIndex |> std.Integer.eq index) f
      ) (self.length xs);

    update' =
      index: f: xs:
      xs
      |> self.update index f
      |> std.kernel.throwIf (
        (index |> std.Integer.lt 0) |> std.Bool.or (index |> std.Integer.gte (self.length xs))
      ) "List.update': index ${toString index} out of bounds";

    groupBy =
      key:
      self.fold std.Attrs.empty (
        acc: x:
        let
          groupKey = key x;
          existing = acc |> std.Attrs.get groupKey |> std.Option.unwrapOr self.empty;
        in
        acc |> std.Attrs.upsert groupKey (existing |> self.append [ x ])
      );
    isSortedBy =
      std.document
        "Returns whether `xs` is sorted under strict `<` comparator `lt` (no adjacent pair has `lt b a`)."
        (
          lt: xs:
          xs
          |> self.tail
          |> std.Option.mapOr true (
            tailList: xs |> self.zip tailList |> self.all ({ fst, snd }: lt snd fst |> std.Bool.not)
          )
        );
    isSorted = std.document "Returns whether `xs` is sorted in ascending order." (
      self.isSortedBy ltCmp
    );

    minBy' = lt: xs: xs |> self.minBy lt |> std.Option.expect' "List.minBy': empty list";
    min' = xs: xs |> self.min |> std.Option.expect' "List.min': empty list";

    maxBy =
      std.document "Returns the first maximum element under strict `<` comparator `lt` as `Option`."
        (
          lt: xs:
          xs
          |> self.head
          |> std.Option.map (
            first: xs |> self.tail' |> self.fold first (acc: x: lt acc x |> std.Bool.branch x acc)
          )
        );
    maxBy' = lt: xs: xs |> self.maxBy lt |> std.Option.expect' "List.maxBy': empty list";
    max = std.document "Returns the maximum element using `<` as `Option`." (self.maxBy ltCmp);
    max' = xs: xs |> self.max |> std.Option.expect' "List.max': empty list";

    deduplicateBy =
      std.document
        "Removes consecutive duplicate elements where `eq prev curr` is true, keeping the first of each run."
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
    deduplicate = std.document "Removes consecutive equal elements (`==`), keeping the first of each run." (
      self.deduplicateBy std.cmp.eq
    );

    uniqueBy =
      std.document
        "Removes duplicate elements anywhere in the list where `eq a b` is true, keeping first occurrences."
        (
          eq:
          self.fold self.empty (
            acc: x: acc |> std.Function.applyIfNot (acc |> self.any (y: eq y x)) (self.append [ x ])
          )
        );

    count = pred: self.fold 0 (c: x: c |> std.Function.applyIf (pred x) (std.Integer.add 1));

    intersperse =
      separator:
      std.Function.applyIfNotBy (xs: self.length xs |> std.Integer.lte 1) (
        xs:
        xs
        |> self.flatMap (x: [
          separator
          x
        ])
        |> self.tail'
      );

    chunk =
      size: xs:
      (size |> std.Integer.lte 0)
      |> std.Bool.branch self.empty (
        self.generate (
          index:
          xs
          |> self.slice (index |> std.Integer.mul size) ((index |> std.Integer.add 1) |> std.Integer.mul size)
        ) ((self.length xs |> std.Integer.add size |> std.Integer.sub 1) |> std.Integer.div' size)
      );

    chunk' =
      size: xs:
      xs
      |> self.chunk size
      |> std.kernel.throwIf (size |> std.Integer.lte 0) "List.chunk': size must be > 0";

    window =
      size: xs:
      ((size |> std.Integer.lte 0) |> std.Bool.or (self.length xs |> std.Integer.lt size))
      |> std.Bool.branch self.empty (
        self.generate (index: xs |> self.slice index (index |> std.Integer.add size)) (
          self.length xs |> std.Integer.sub size |> std.Integer.add 1
        )
      );

    window' =
      size: xs:
      xs
      |> self.window size
      |> std.kernel.throwIf (size |> std.Integer.lte 0) "List.window': size must be > 0";
  }
)
