{ std }:
let
  inherit (std) List;
  words = std.String.words;
  nums = text: text |> std.String.words |> List.map std.Integer.parse';
in
std.test {
  reducible- = std.test.of' std.Reducible;
  chainable- = std.test.of' std.Chainable;
  keyedFilterable- = std.test.of' std.KeyedFilterable;
  keyedTraversable- = std.test.of' std.KeyedTraversable;

  target = List;
  values = [
    [ ]
    [ 1 ]
    (nums "2 3")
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
      reducible- = std.test.of' std.Reducible;
      target = List.Dual;
      values = [
        [ ]
        [ 1 ]
        (nums "2 3")
      ];
    };

    filterWithKey =
      words "a b c d"
      |> List.filterWithKey (index: _: std.Integer.isEven index)
      |> std.test.eq (words "a c");

    partitionWithKey =
      nums "10 20 30"
      |> List.partitionWithKey (index: _: index == 1)
      |> std.test.eq {
        matched = [ 20 ];
        rest = nums "10 30";
      };

    reduceNonEmpty = nums "1 2 3" |> List.reduce std.Integer.add |> std.test.eq (std.Option.Some 6);
    reduceEmpty = [ ] |> List.reduce std.Integer.add |> std.test.eq std.Option.None;

    unfoldCountdown =
      3
      |> List.unfold (
        count:
        count
        |> std.Integer.gt 0
        |> std.Bool.thenSome {
          value = count;
          next = count |> std.Integer.sub 1;
        }
      )
      |> std.test.eq (nums "3 2 1");

    parameterizedContract = nums "3 1 2" |> (List std.Integer).sort |> std.test.eq (nums "1 2 3");

    traverseOption =
      nums "1 2 3"
      |> List.traverse std.Option (value: std.Option.Some (value |> std.Integer.mul 2))
      |> std.test.eq (std.Option.Some (nums "2 4 6"));

    traverseValidation =
      nums "1 -2 3 0"
      |> List.traverse std.Validation (
        value:
        value
        |> std.Integer.gt 0
        |> std.Bool.branch (std.Validation.Valid value) (
          std.Validation.Invalid [ "non-pos:${std.Integer.display value}" ]
        )
      )
      |> std.test.eq (std.Validation.Invalid (words "non-pos:-2 non-pos:0"));

    slice = nums "0 1 2 3 4" |> List.slice 1 4 |> std.test.eq (nums "1 2 3");
    takeWhile = nums "1 2 5 2" |> List.takeWhile (std.Integer.lt 4) |> std.test.eq (nums "1 2");
    takeLast = nums "1 2 3 4" |> List.takeLast 2 |> std.test.eq (nums "3 4");
    dropLast = nums "1 2 3 4" |> List.dropLast 2 |> std.test.eq (nums "1 2");
    pushFrontBack =
      [ 2 ]
      |> List.pushFront 1
      |> List.pushBack 3
      |> std.test.eq (nums "1 2 3");
    insertAndRemoveAt =
      nums "1 3"
      |> List.insertAt 1 2
      |> List.removeAt 0
      |> std.test.eq (nums "2 3");

    splitAt =
      nums "1 2 3 4"
      |> List.splitAt 2
      |> std.test.eq {
        _0 = nums "1 2";
        _1 = nums "3 4";
      };

    span =
      nums "1 2 5 2"
      |> List.span (std.Integer.lt 4)
      |> std.test.eq {
        _0 = nums "1 2";
        _1 = nums "5 2";
      };

    split =
      nums "1 0 2 3 0"
      |> List.split 0
      |> std.test.eq [
        [ 1 ]
        (nums "2 3")
        [ ]
      ];

    scan = nums "1 2 3" |> List.scan 0 std.Integer.add |> std.test.eq (nums "0 1 3 6");

    foldRight =
      words "a b c" |> List.foldRight "end" (item: acc: "${item}:${acc}") |> std.test.eq "a:b:c:end";

    startsWith = nums "1 2 3" |> List.startsWith (nums "1 2") |> std.test.ok;
    endsWith = nums "1 2 3" |> List.endsWith (nums "2 3") |> std.test.ok;
    stripStart = nums "1 2 3" |> List.stripStart [ 1 ] |> std.test.eq (std.Option.Some (nums "2 3"));
    stripEnd = nums "1 2 3" |> List.stripEnd [ 3 ] |> std.test.eq (std.Option.Some (nums "1 2"));

    deduplicateAdjacent = nums "1 1 2 2 2 1" |> List.deduplicateAdjacent |> std.test.eq (nums "1 2 1");

    deduplicateBy =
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
      |> List.deduplicateBy (std.Integer.by (entry: entry.key)).eq
      |> List.map (entry: entry.value)
      |> std.test.eq (words "a b");

    deduplicateOn =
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
      |> List.deduplicateOn ({ k, ... }: k)
      |> List.map ({ v, ... }: v)
      |> std.test.eq (words "a b");

    groupAdjacent =
      nums "1 1 2 2 2 1"
      |> List.groupAdjacent
      |> std.test.eq [
        (nums "1 1")
        (nums "2 2 2")
        [ 1 ]
      ];

    groupAdjacentOn =
      [
        {
          k = 1;
          v = "a";
        }
        {
          k = 1;
          v = "b";
        }
        {
          k = 2;
          v = "c";
        }
      ]
      |> List.groupAdjacentOn ({ k, ... }: k)
      |> List.map (List.map ({ v, ... }: v))
      |> std.test.eq [
        (words "a b")
        [ "c" ]
      ];

    groupBy =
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
      |> List.groupBy ({ kind, ... }: kind)
      |> std.Attrs.map (List.map ({ value, ... }: value))
      |> std.test.eq {
        a = nums "1 3";
        b = [ 2 ];
      };

    keyBy =
      [
        {
          name = "a";
          v = 1;
        }
        {
          name = "b";
          v = 2;
        }
      ]
      |> List.keyBy ({ name, ... }: name)
      |> std.test.eq {
        a = {
          name = "a";
          v = 1;
        };
        b = {
          name = "b";
          v = 2;
        };
      };

    counts =
      words "a b a c a"
      |> List.counts
      |> std.test.eq {
        a = 3;
        b = 1;
        c = 1;
      };

    chunk =
      nums "1 2 3 4 5"
      |> List.chunk 2
      |> std.test.eq [
        (nums "1 2")
        (nums "3 4")
        [ 5 ]
      ];

    window =
      nums "1 2 3 4"
      |> List.window 2
      |> std.test.eq [
        (nums "1 2")
        (nums "2 3")
        (nums "3 4")
      ];

    windowTuple =
      nums "1 2 3 4"
      |> List.windowTuple 2
      |> std.test.eq [
        (std.Tuple.pair 1 2)
        (std.Tuple.pair 2 3)
        (std.Tuple.pair 3 4)
      ];

    stride = nums "0 1 2 3 4 5" |> List.stride 2 |> std.test.eq (nums "0 2 4");

    zipUnzip =
      nums "1 2"
      |> List.zip (words "a b")
      |> List.unzip
      |> std.test.eq {
        _0 = nums "1 2";
        _1 = words "a b";
      };

    intercalate =
      [
        (nums "1 2")
        [ 3 ]
      ]
      |> List.intercalate [ 0 ]
      |> std.test.eq (nums "1 2 0 3");

    transpose =
      [
        (nums "1 2 3")
        (nums "4 5")
      ]
      |> List.transpose
      |> std.test.eq [
        (nums "1 4")
        (nums "2 5")
        [ 3 ]
      ];

    interleave = nums "1 2" |> List.interleave (nums "10 20 30") |> std.test.eq (nums "1 10 2 20 30");

    interleaveAll =
      [
        (nums "1 2")
        (nums "10 20 30")
        [ 100 ]
      ]
      |> List.interleaveAll
      |> std.test.eq (nums "1 10 100 2 20 30");

    sortOn =
      [
        { n = 3; }
        { n = 1; }
        { n = 2; }
      ]
      |> List.sortOn ({ n }: n)
      |> std.test.eq [
        { n = 1; }
        { n = 2; }
        { n = 3; }
      ];

    minOn =
      [
        { n = 3; }
        { n = 1; }
        { n = 2; }
      ]
      |> List.minOn ({ n }: n)
      |> std.test.eq (std.Option.Some { n = 1; });

    subtract = nums "1 2 3 4" |> List.subtract (nums "2 4") |> std.test.eq (nums "1 3");
    intersect = nums "1 2 3 4" |> List.intersect (nums "2 4 5") |> std.test.eq (nums "2 4");

    keyOf = nums "10 20 30" |> List.keyOf 20 |> std.test.eq (std.Option.Some 1);
    singleSome = [ 42 ] |> List.single |> std.test.eq (std.Option.Some 42);
    singleEmpty = [ ] |> List.single |> std.test.eq std.Option.None;
    singleMany = nums "1 2" |> List.single |> std.test.eq std.Option.None;
    findLast = nums "1 2 3 2" |> List.findLast std.Integer.isEven |> std.test.eq (std.Option.Some 2);
    findKeyLast =
      nums "1 2 3 2" |> List.findKeyLast std.Integer.isEven |> std.test.eq (std.Option.Some 3);

    commonPrefix = nums "1 2 3" |> List.commonPrefix (nums "1 2 4") |> std.test.eq (nums "1 2");
    commonPrefixAll =
      [
        (nums "1 2 3")
        (nums "1 2 4")
        (nums "1 9")
      ]
      |> List.commonPrefixAll
      |> std.test.eq [ 1 ];
    commonSuffix = nums "1 2 3" |> List.commonSuffix (nums "9 2 3") |> std.test.eq (nums "2 3");
    commonSuffixAll =
      [
        (nums "1 2 3")
        (nums "9 2 3")
        [ 3 ]
      ]
      |> List.commonSuffixAll
      |> std.test.eq [ 3 ];

    prefixes =
      nums "1 2"
      |> List.prefixes
      |> std.test.eq [
        [ ]
        [ 1 ]
        (nums "1 2")
      ];
    suffixes =
      nums "1 2"
      |> List.suffixes
      |> std.test.eq [
        (nums "1 2")
        [ 2 ]
        [ ]
      ];

    combinations =
      nums "1 2 3"
      |> List.combinations 2
      |> std.test.eq [
        (nums "1 2")
        (nums "1 3")
        (nums "2 3")
      ];
    permutations =
      nums "1 2 3"
      |> List.permutations
      |> List.length
      |> std.test.eq 6;
    subsequences =
      nums "1 2"
      |> List.subsequences
      |> std.test.eq [
        [ ]
        [ 1 ]
        [ 2 ]
        (nums "1 2")
      ];

    reachableCyclicGraph =
      let
        graph = {
          a = words "b c";
          b = words "c d";
          c = [ "a" ];
          d = [ ];
        };
      in
      [ "a" ]
      |> List.reachable (node: graph |> std.Attrs.get node |> std.Option.unwrapOr List.empty)
      |> List.sort
      |> std.test.eq (words "a b c d");

    reachableWithCustomKey =
      [
        {
          id = 1;
          deps = [ 2 ];
        }
      ]
      |> List.reachableWith {
        key = { id, ... }: id;
        next =
          { deps, ... }:
          deps
          |> List.map (dep: {
            id = dep;
            deps = dep |> std.Integer.lt 3 |> std.Bool.branch [ (dep + 1) ] [ 1 ];
          });
      }
      |> List.map ({ id, ... }: id)
      |> std.test.eq (nums "1 2 3");
  };
}
<| {
  NonEmpty =
    std.test {
      combinable- = std.test.of' std.Combinable;
      chainable- = std.test.of' std.Chainable;
      keyedTraversable- = std.test.of' std.KeyedTraversable;

      target = List.NonEmpty;
      values = [
        [ 1 ]
        (nums "2 3")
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
        fromListEmpty = [ ] |> List.NonEmpty.fromList |> std.test.eq std.Option.None;
        fromListNonEmpty =
          nums "1 2" |> List.NonEmpty.fromList |> std.test.eq (std.Option.Some (nums "1 2"));
        head = nums "3 1 2" |> List.NonEmpty.head |> std.test.eq 3;
        tail = nums "3 1 2" |> List.NonEmpty.tail |> std.test.eq (nums "1 2");
        last = nums "3 1 2" |> List.NonEmpty.last |> std.test.eq 2;
        init = nums "3 1 2" |> List.NonEmpty.init |> std.test.eq (nums "3 1");
        reduceBang = nums "3 1 2" |> List.NonEmpty.reduce' std.Integer.add |> std.test.eq 6;
        reduceBangOrder =
          words "a b c" |> List.NonEmpty.reduce' (acc: item: "${acc}-${item}") |> std.test.eq "a-b-c";
        minAndMax =
          (nums "3 1 2" |> List.NonEmpty.min') == 1
          && (nums "3 1 2" |> List.NonEmpty.max') == 3
          && (nums "3 1 2" |> List.NonEmpty.min) == std.Option.Some 1
          && (nums "3 1 2" |> List.NonEmpty.max) == std.Option.Some 3
          |> std.test.ok;
        fitsContract =
          ([ 1 ] |> std.Contract.lte List.NonEmpty)
          && !([ ] |> std.Contract.lte List.NonEmpty)
          && (List.NonEmpty std.Integer |> std.Contract.lte (List std.Integer))
          |> std.test.ok;
      };
    }
    <| { };
}
