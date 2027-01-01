{ std }:
std.document ''
  List contract (`Reducible`, `Chainable`, `KeyedFilterable`, `KeyedTraversable`, callable as `std.List Element`) and pipe-last list operations.
''
<| std.define (
  self:
  let
    firstMismatch =
      pred: list:
      list
      |> self.toListWithKey
      |> self.find ({ value, ... }: pred value |> std.Bool.not)
      |> std.Option.map ({ key, ... }: key);
    compareLess = left: right: left |> std.cmp.lt right;
  in
  std.Contract.Parameterized (List: List std.Any) (element: std.Contract.List { tail = element; })
  // {
    reducible- = std.Reducible;
    chainable- = std.Chainable;
    keyedFilterable- = std.KeyedFilterable;
    keyedTraversable- = std.KeyedTraversable;

    NonEmpty =
      std.document "Non-empty list contract (`[ T, ...T ]`, callable as `std.List.NonEmpty Element`), implementing `Combinable`, `Chainable`, `KeyedTraversable`, with total `head`, `tail`, `last`, `init`, `reduce'`, `minBy'`, `min'`, `maxBy'`, `max'`."
      <| std.define (
        nonEmptySelf:
        std.Contract.Parameterized (NonEmpty: NonEmpty std.Any) (
          element:
          std.Contract.List {
            elements = [ element ];
            tail = element;
          }
        )
        // {
          combinable- = std.Combinable;
          chainable- = std.Chainable;
          keyedTraversable- = std.KeyedTraversable;

          fromList = std.Option.takeIfNotBy self.isEmpty;

          inherit (self)
            combine
            pure
            map
            flatMap
            fold
            traverseWithKey
            ;

          head = self.head';
          tail = self.tail';
          last = self.last';
          init = self.init';
          reduce' =
            std.document
              "Total left-to-right reduction of a non-empty list using its first element as the initial accumulator."
              (fn: list: list |> nonEmptySelf.tail |> self.fold (nonEmptySelf.head list) fn);
          minBy' = lt: nonEmptySelf.reduce' (best: item: lt item best |> std.Bool.branch item best);
          min' = nonEmptySelf.minBy' compareLess;
          maxBy' = lt: nonEmptySelf.reduce' (best: item: lt best item |> std.Bool.branch item best);
          max' = nonEmptySelf.maxBy' compareLess;
        }
      );

    all = std.__builtins.all;
    any = std.__builtins.any;
    filter = std.__builtins.filter;
    flatMap = std.__builtins.concatMap;
    generate =
      std.alias [
        "genList"
        "tabulate"
      ]
      <| std.__builtins.genList;
    length = std.__builtins.length;
    map = std.__builtins.map;

    empty = [ ];
    combine = right: left: left ++ right;
    append = self.combine;
    pure = value: [ value ];
    isEmpty = list: self.length list |> std.Integer.eq 0;

    head = self.get 0;
    head' = list: list |> self.head |> std.Option.expect' "std.List.head': empty list";
    tail = list: list |> std.Option.takeIfNotBy self.isEmpty |> std.Option.map (self.drop 1);
    tail' = list: list |> self.tail |> std.Option.expect' "std.List.tail': empty list";

    contains = std.__builtins.elem;
    flatten = std.__builtins.concatLists;
    filterMap = fn: self.flatMap (item: fn item |> std.Option.toList);
    filterMapWithKey =
      fn: list:
      list |> self.toListWithKey |> self.flatMap ({ key, value }: fn key value |> std.Option.toList);

    fold =
      init: fn: list:
      std.__builtins.foldl' fn init list |> std.seq init;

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

    deduplicate =
      std.document "Removes duplicate elements anywhere in the list (`==`), keeping first occurrences."
      <| std.alias [
        "unique"
        "nub"
      ]
      <| self.fold self.empty (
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

    reachableWith =
      std.document "Computes all nodes reachable from `starts` via `{ key ? std.Function.id, next }` (`next : item -> List item`, deduplicating visited nodes by comparable `key : item -> Key`; backed by `builtins.genericClosure`)."
      <| std.alias [
        "closureWith"
        "closureBy"
        "genericClosure"
      ]
      <| (
        {
          key ? std.Function.id,
          next,
        }:
        starts:
        let
          wrap = value: {
            key = key value;
            inherit value;
          };
        in
        std.__builtins.genericClosure {
          startSet = starts |> self.map wrap;
          operator = { value, ... }: next value |> self.map wrap;
        }
        |> self.map ({ value, ... }: value)
      );

    reachable =
      std.document "Computes all nodes reachable from `starts` via `next : item -> List item`, deduplicating comparable items directly."
      <| std.alias [
        "closure"
        "genericClosure"
      ]
      <| (next: self.reachableWith { inherit next; });

    repeat =
      std.alias [ "replicate" ]
      <| (count: value: self.generate (std.Function.const value) (count |> std.Integer.max 0));

    get =
      index: list:
      index
      |> std.Integer.gte 0
      |> std.Bool.and (index |> std.Integer.lt (self.length list))
      |> std.Bool.thenSome (std.__builtins.elemAt list index);

    toListWithKey =
      std.alias [ "enumerate" ]
      <| (
        list:
        list
        |> self.length
        |> self.generate (key: {
          inherit key;
          value = list |> self.get' key;
        })
      );

    reverse =
      list:
      let
        length = list |> self.length;
        lastIndex = length |> std.Integer.sub 1;
      in
      length |> self.generate (index: list |> self.get' (lastIndex |> std.Integer.sub index));

    traverseWithKey =
      applicable: transform: list:
      list
      |> self.toListWithKey
      |> self.fold (applicable.pure self.empty) (
        acc:
        { key, value }:
        applicable.pure (output: updated: output |> self.append [ updated ])
        |> applicable.apply acc
        |> applicable.apply (transform key value)
      );

    sortBy = std.document "Sorts a list using a strict `<` comparator (`left: right: Bool`)." std.__builtins.sort;
    sortOn =
      std.document "Sorts a list in ascending order by projected key `key : item -> Key`."
      <| std.alias [ "sortByKey" ]
      <| (key: self.sortBy (left: right: key left |> std.cmp.lt (key right)));
    sort = std.document "Sorts a list in ascending order using `<`." (self.sortBy compareLess);

    last = list: list |> self.get (self.length list |> std.Integer.sub 1);
    last' = list: list |> self.last |> std.Option.expect' "std.List.last': empty list";

    get' = index: list: std.__builtins.elemAt list index;

    zipWith =
      fn: right: left:
      std.Integer.min (self.length left) (self.length right)
      |> self.generate (index: fn (left |> self.get' index) (right |> self.get' index));

    zip = self.zipWith std.Tuple.pair;

    unzip =
      std.document
        "Splits a list of `{ _0; _1; }` tuples into `{ _0; _1; }` lists (dual of `std.List.zip`)."
        (pairs: {
          _0 = pairs |> self.map std.Tuple.first;
          _1 = pairs |> self.map std.Tuple.second;
        });

    slice =
      std.alias [ "sublist" ]
      <| (
        start: end: list:
        let
          lo = start |> std.Integer.clamp 0 (self.length list);
          hi = end |> std.Integer.clamp lo (self.length list);
        in
        hi |> std.Integer.sub lo |> self.generate (index: list |> self.get' (lo |> std.Integer.add index))
      );

    take = count: self.slice 0 count;
    drop = count: list: list |> self.slice count (self.length list);

    takeLast =
      std.document "Takes the last `count` elements of `list`."
      <| (
        count: list: list |> self.drop (self.length list |> std.Integer.sub (count |> std.Integer.max 0))
      );

    dropLast =
      std.document "Drops the last `count` elements of `list`."
      <| (
        count: list: list |> self.take (self.length list |> std.Integer.sub (count |> std.Integer.max 0))
      );

    stride =
      std.document "Takes every `step`-th element starting at index 0 (`step <= 0` returns empty list)."
      <| std.alias [
        "stepBy"
        "everyNth"
      ]
      <| (
        step: list:
        step
        |> std.Integer.lte 0
        |> std.Bool.branch self.empty (
          list
          |> self.length
          |> std.Integer.add step
          |> std.Integer.sub 1
          |> std.Integer.div' step
          |> self.generate (index: list |> self.get' (index |> std.Integer.mul step))
        )
      );

    stride' = std.Function.Contract std.Integer.Positive std.Function self.stride;

    splitAt =
      std.document "Splits `list` at `index` into `{ _0 = take index; _1 = drop index; }`."
      <| (index: list: {
        _0 = list |> self.take index;
        _1 = list |> self.drop index;
      });

    init =
      list:
      list
      |> std.Option.takeIfNotBy self.isEmpty
      |> std.Option.map (self.slice 0 (self.length list |> std.Integer.sub 1));
    init' = list: list |> self.init |> std.Option.expect' "std.List.init': empty list";

    takeWhile =
      pred: list: list |> firstMismatch pred |> std.Option.mapOr list (stop: list |> self.take stop);
    dropWhile =
      pred: list:
      list |> firstMismatch pred |> std.Option.mapOr self.empty (stop: list |> self.drop stop);

    span =
      std.document "Splits `list` into `{ _0 = leading elements matching pred; _1 = remainder; }` in a single pass."
      <| std.alias [ "splitWhile" ]
      <| (
        pred: list:
        list
        |> firstMismatch pred
        |> std.Option.mapOr {
          _0 = list;
          _1 = self.empty;
        } (stop: list |> self.splitAt stop)
      );

    splitBy =
      std.document "Splits `list` into sublists on every element matching `pred` (omitting separators)."
      <| (
        pred: list:
        list
        |>
          self.fold
            {
              current = self.empty;
              groups = self.empty;
            }
            (
              acc: item:
              pred item
              |>
                std.Bool.branch
                  {
                    current = self.empty;
                    groups = acc.groups ++ [ acc.current ];
                  }
                  {
                    current = acc.current ++ [ item ];
                    inherit (acc) groups;
                  }
            )
        |> ({ current, groups }: groups ++ [ current ])
      );

    split =
      std.document "Splits `list` into sublists on every element equal to `separator`."
      <| (separator: self.splitBy (std.cmp.eq separator));

    scan =
      std.document "Left-to-right running fold returning all intermediate accumulators starting with `init` (`[ 1 2 3 ] |> std.List.scan 0 std.Integer.add == [ 0 1 3 6 ]`)."
      <| std.alias [ "scanl" ]
      <| (
        init: fn: list:
        (
          list
          |>
            self.fold
              {
                acc = init;
                out = [ init ];
              }
              (
                state: item:
                let
                  next = fn state.acc item;
                in
                {
                  acc = next;
                  out = state.out ++ [ next ];
                }
              )
        ).out
      );

    foldRight =
      std.document "Right-associative fold (`list |> std.List.foldRight init (item: acc: ...)`)."
      <| std.alias [
        "foldr"
        "rfold"
      ]
      <| (
        init: fn: list:
        list |> self.reverse |> self.fold init (acc: item: fn item acc)
      );

    startsWith =
      std.document "Returns whether `list` starts with `prefix`."
      <| std.alias [
        "hasPrefix"
        "isPrefixOf"
      ]
      <| (prefix: list: (list |> self.take (self.length prefix)) == prefix);

    endsWith =
      std.document "Returns whether `list` ends with `suffix`."
      <| std.alias [
        "hasSuffix"
        "isSuffixOf"
      ]
      <| (
        suffix: list:
        let
          listLength = self.length list;
          suffixLength = self.length suffix;
        in
        listLength
        |> std.Integer.gte suffixLength
        |> std.Bool.and ((list |> self.drop (listLength |> std.Integer.sub suffixLength)) == suffix)
      );

    stripStart =
      std.document "Strips leading `prefix` from `list` as `Option (List T)`."
      <| std.alias [
        "stripPrefix"
        "removePrefix"
      ]
      <| (
        prefix: list:
        list |> self.startsWith prefix |> std.Bool.thenSome (list |> self.drop (self.length prefix))
      );

    stripStart' =
      std.document "Strips leading `prefix` from `list`, throwing if absent."
      <| (
        prefix: list:
        list |> self.stripStart prefix |> std.Option.expect' "std.List.stripStart': missing prefix"
      );

    stripEnd =
      std.document "Strips trailing `suffix` from `list` as `Option (List T)`."
      <| std.alias [
        "stripSuffix"
        "removeSuffix"
      ]
      <| (
        suffix: list:
        list
        |> self.endsWith suffix
        |> std.Bool.thenSome (list |> self.take (self.length list |> std.Integer.sub (self.length suffix)))
      );

    stripEnd' =
      std.document "Strips trailing `suffix` from `list`, throwing if absent."
      <| (
        suffix: list:
        list |> self.stripEnd suffix |> std.Option.expect' "std.List.stripEnd': missing suffix"
      );

    pushFront =
      std.alias [
        "cons"
        "prepend"
      ]
      <| (value: list: [ value ] |> self.append list);
    pushBack = std.alias [ "snoc" ] <| (value: self.append [ value ]);

    insertAt =
      std.document "Inserts `value` at `index` (clamped to `[0, length]`)."
      <| (
        index: value: list:
        let
          parts = list |> self.splitAt index;
        in
        parts._0 ++ [ value ] ++ parts._1
      );

    removeAt =
      std.document "Removes the element at `index` if present."
      <| (index: self.filterWithKey (currIndex: _: currIndex != index));

    subtract =
      std.document "Returns elements of `list` not contained in `removed` (`list |> std.List.subtract removed`)."
      <| std.alias [
        "subtractLists"
        "difference"
      ]
      <| (removed: self.filter (item: !(removed |> self.contains item)));

    intersect =
      std.document "Returns elements of `list` also contained in `other` (`list |> std.List.intersect other`)."
      <| std.alias [ "intersectLists" ]
      <| (other: self.filter (item: other |> self.contains item));

    update =
      index: fn: list:
      list
      |> self.length
      |> self.generate (
        currIndex:
        list |> self.get' currIndex |> std.Function.applyIf (currIndex |> std.Integer.eq index) fn
      );

    update' =
      index: fn: list:
      list
      |> self.update index fn
      |> std.throwIf (
        index |> std.Integer.lt 0 |> std.Bool.or (index |> std.Integer.gte (self.length list))
      ) "std.List.update': index ${std.Integer.display index} out of bounds";

    groupBy = std.document "Groups elements into an attrset of lists keyed by `key : item -> String`." std.__builtins.groupBy;

    keyBy =
      std.document "Indexes elements into an attrset keyed by `key : item -> String` (last wins on duplicate keys)."
      <| std.alias [
        "associateBy"
        "indexBy"
      ]
      <| (
        key: list:
        list
        |> self.map (value: {
          name = key value;
          inherit value;
        })
        |> std.Attrs.fromEntries
      );

    countsBy =
      std.document "Counts occurrences per key `key : item -> String`, returning `Attrs Integer`."
      <| std.alias [
        "frequenciesBy"
        "eachCount"
      ]
      <| (key: list: list |> self.groupBy key |> std.Attrs.map self.length);

    counts =
      std.document "Counts occurrences of each string in `list`, returning `Attrs Integer`."
      <| std.alias [
        "frequencies"
        "histogram"
      ]
      <| self.countsBy std.Function.id;
    isSortedBy =
      std.document
        "Returns whether `list` is sorted under strict `<` comparator `lt` (no adjacent pair has `lt right left`)."
        (
          lt: list:
          list
          |> self.tail
          |> std.Option.mapOr true (
            tailList: list |> self.zip tailList |> self.all ({ _0, _1 }: lt _1 _0 |> std.Bool.not)
          )
        );
    isSorted = std.document "Returns whether `list` is sorted in ascending order." (
      self.isSortedBy compareLess
    );

    deduplicateAdjacentBy =
      std.document "Removes consecutive duplicate elements where `eq prev curr` is true, keeping the first of each run."
      <| std.alias [
        "dedupBy"
        "uniqueAdjacentBy"
      ]
      <| (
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
    deduplicateAdjacent =
      std.document "Removes consecutive equal elements (`==`), keeping the first of each run."
      <| std.alias [
        "uniq"
        "dedup"
        "uniqueAdjacent"
      ]
      <| self.deduplicateAdjacentBy std.cmp.eq;

    deduplicateBy =
      std.document "Removes duplicate elements anywhere in the list where `eq left right` is true, keeping first occurrences."
      <| std.alias [
        "uniqueBy"
        "nubBy"
      ]
      <| (
        eq:
        self.fold self.empty (
          acc: item:
          acc |> std.Function.applyIfNot (acc |> self.any (seen: eq seen item)) (self.append [ item ])
        )
      );

    deduplicateOn =
      std.document "Removes duplicate elements by projected key `key : item -> Key`, keeping first occurrences."
      <| std.alias [
        "distinctBy"
        "nubOn"
      ]
      <| (key: self.deduplicateBy (left: right: key left == key right));

    groupAdjacentBy =
      std.document "Groups consecutive elements where `eq prev curr` is true into non-empty sublists."
      <| std.alias [
        "chunkBy"
        "groupRunsBy"
      ]
      <| (
        eq: list:
        list
        |> self.head
        |> std.Option.mapOr self.empty (
          first:
          list
          |> self.tail'
          |>
            self.fold
              {
                prev = first;
                current = [ first ];
                groups = self.empty;
              }
              (
                acc: item:
                eq acc.prev item
                |>
                  std.Bool.branch
                    {
                      prev = item;
                      current = acc.current ++ [ item ];
                      inherit (acc) groups;
                    }
                    {
                      prev = item;
                      current = [ item ];
                      groups = acc.groups ++ [ acc.current ];
                    }
              )
          |> ({ current, groups, ... }: groups ++ [ current ])
        )
      );

    groupAdjacent =
      std.document "Groups consecutive equal elements (`==`) into non-empty sublists."
      <| std.alias [
        "group"
        "chunkBy"
      ]
      <| self.groupAdjacentBy std.cmp.eq;

    groupAdjacentOn =
      std.document "Groups consecutive elements with equal projected key `key : item -> Key`."
      <| std.alias [ "groupOn" ]
      <| (key: self.groupAdjacentBy (left: right: key left == key right));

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

    intercalate =
      std.document "Inserts `separator` list between elements of `lists` and flattens the result."
      <| (separator: lists: lists |> self.intersperse separator |> self.flatten);

    transpose =
      std.document "Transposes rows and columns of a list of lists (ragged rows drop exhausted columns)."
      <| std.alias [ "zipAll" ]
      <| (
        lists:
        lists
        |> self.map self.length
        |> self.max
        |> std.Option.unwrapOr 0
        |> self.generate (col: lists |> self.filterMap (self.get col))
      );

    interleaveAll =
      std.document "Alternates elements round-robin across a list of lists (preserving leftover tails)."
      <| (lists: lists |> self.transpose |> self.flatten);

    interleave =
      std.document "Alternates elements from `list` and `other` (`list |> std.List.interleave other`)."
      <| (
        other: list:
        [
          list
          other
        ]
        |> self.interleaveAll
      );

    commonPrefix =
      std.document "Returns the longest common leading elements of `list` and `other`."
      <| (
        other: list:
        list
        |> self.zip other
        |> self.takeWhile ({ _0, _1 }: _0 == _1)
        |> self.map std.Tuple.first
      );

    commonPrefixAll =
      std.document "Returns the longest common prefix across a list of lists."
      <| (
        lists:
        lists |> self.reduce (acc: item: acc |> self.commonPrefix item) |> std.Option.unwrapOr self.empty
      );

    commonSuffix =
      std.document "Returns the longest common trailing elements of `list` and `other`."
      <| (
        other: list:
        list
        |> self.reverse
        |> self.commonPrefix (other |> self.reverse)
        |> self.reverse
      );

    commonSuffixAll =
      std.document "Returns the longest common suffix across a list of lists."
      <| (
        lists:
        lists |> self.reduce (acc: item: acc |> self.commonSuffix item) |> std.Option.unwrapOr self.empty
      );

    prefixes =
      std.document "Returns all prefixes of `list` from empty to full (`[ 1 2 ] -> [ [ ] [ 1 ] [ 1 2 ] ]`)."
      <| std.alias [ "inits" ]
      <| (
        list:
        list
        |> self.length
        |> std.Integer.add 1
        |> self.generate (count: list |> self.take count)
      );

    suffixes =
      std.document "Returns all suffixes of `list` from full to empty (`[ 1 2 ] -> [ [ 1 2 ] [ 2 ] [ ] ]`)."
      <| std.alias [ "tails" ]
      <| (
        list:
        list
        |> self.length
        |> std.Integer.add 1
        |> self.generate (count: list |> self.drop count)
      );

    combinations =
      std.document "Returns all `size`-element combinations of `list` preserving element order."
      <| std.Function.fix (
        recurse: size: list:
        std.Bool.cond
          [
            {
              when = size == 0;
              value = [ self.empty ];
            }
            {
              when = (size |> std.Integer.lt 0) || (size |> std.Integer.gt (self.length list));
              value = self.empty;
            }
          ]
          (
            let
              head = list |> self.head';
              tail = list |> self.tail';
            in
            (tail |> recurse (size |> std.Integer.sub 1) |> self.map (self.pushFront head))
            ++ (tail |> recurse size)
          )
      );

    permutations =
      std.document "Returns all permutations of `list`."
      <| std.Function.fix (
        recurse: list:
        self.isEmpty list
        |> std.Bool.branch [ self.empty ] (
          list
          |> self.toListWithKey
          |> self.flatMap (
            { key, value }:
            list
            |> self.removeAt key
            |> recurse
            |> self.map (self.pushFront value)
          )
        )
      );

    subsequences =
      std.document "Returns all subsequences (powerset) of `list`."
      <| std.alias [ "powerset" ]
      <| self.fold [ self.empty ] (acc: item: acc ++ (acc |> self.map (self.pushBack item)));

    chunk =
      std.alias [
        "chunks"
        "chunksOf"
      ]
      <| (
        size: list:
        size
        |> std.Integer.lte 0
        |> std.Bool.branch self.empty (
          list
          |> self.length
          |> std.Integer.add size
          |> std.Integer.sub 1
          |> std.Integer.div' size
          |> self.generate (
            index:
            list
            |> self.slice (index |> std.Integer.mul size) (index |> std.Integer.add 1 |> std.Integer.mul size)
          )
        )
      );

    chunk' = std.Function.Contract std.Integer.Positive std.Function self.chunk;

    window =
      std.alias [
        "windows"
        "sliding"
      ]
      <| (
        size: list:
        size
        |> std.Integer.lte 0
        |> std.Bool.or (self.length list |> std.Integer.lt size)
        |> std.Bool.branch self.empty (
          list
          |> self.length
          |> std.Integer.sub size
          |> std.Integer.add 1
          |> self.generate (index: list |> self.slice index (index |> std.Integer.add size))
        )
      );

    window' = std.Function.Contract std.Integer.Positive std.Function self.window;

    windowTuple =
      std.document "Sliding windows of `size` elements returned as fixed-arity `std.Tuple`s."
      <| std.alias [
        "tupleWindows"
        "pairwise"
        "zipWithNext"
      ]
      <| (size: list: list |> self.window size |> self.map std.Tuple.fromList);

    windowTuple' = std.Function.Contract std.Integer.Positive std.Function self.windowTuple;
  }
)
