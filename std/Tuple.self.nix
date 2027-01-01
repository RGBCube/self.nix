{ std }:
std.document ''
  Fixed-arity heterogeneous tuple contract (`std.Tuple` = 0-tuple `{ }`, variadic via `__functor`: `std.Tuple A`, `std.Tuple A B`, `std.Tuple A B C`, ... matching closed `{ _0 = A; _1 = B; ...; }`) and tuple operations (`empty`, `pair`, `fromList`, `toList`, `length`, `first`, `second`, `third`, `get`, `get'`, `mapAt`, `mapFirst`, `mapSecond`, `mapAll`, `reverse`, `curry`, `uncurry`).
''
<| std.alias [ "Pair" ]
<| std.define (
  self:
  let
    build =
      elements:
      std.Contract.Attrs { fields = self.fromList elements; }
      // std.callable (next: self // build (elements ++ [ next ]));
  in
  std.test {
    variadicContracts =
      ({ } |> std.Contract.lte self)
      && !({ _0 = 1; } |> std.Contract.lte self)
      && ({ _0 = 1; } |> std.Contract.lte (self std.Integer))
      && !(
        {
          _0 = 1;
          _1 = "a";
        }
        |> std.Contract.lte (self std.Integer)
      )
      && (
        {
          _0 = 1;
          _1 = "a";
        }
        |> std.Contract.lte (self std.Integer std.String)
      )
      && !(
        {
          _0 = 1;
          _1 = 2;
        }
        |> std.Contract.lte (self std.Integer std.String)
      )
      && (
        {
          _0 = 1;
          _1 = "a";
          _2 = true;
        }
        |> std.Contract.lte (self std.Integer std.String std.Bool)
      )
      && !(
        {
          _0 = 1;
          _1 = "a";
        }
        |> std.Contract.lte (self std.Integer std.String std.Bool)
      )
      |> std.test.ok;
    fromAndToList =
      let
        twelve = std.Integer.rangeExclusive 0 12;
      in
      (
        [
          1
          "a"
          true
        ]
        |> self.fromList
      ) == {
        _0 = 1;
        _1 = "a";
        _2 = true;
      }
      && (twelve |> self.fromList |> self.toList) == twelve
      && ([ ] |> self.fromList) == self.empty
      && (self.empty |> self.toList) == [ ]
      |> std.test.ok;
    pairOps =
      let
        p = self.pair 3 "hi";
      in
      p == {
        _0 = 3;
        _1 = "hi";
      }
      && (p |> self.first) == 3
      && (p |> self.second) == "hi"
      && (p |> self.get 1) == std.Option.Some "hi"
      && (p |> self.get 2) == std.Option.None
      && (p |> self.get' 0) == 3
      && (p |> self.mapFirst (std.Integer.add 1)) == self.pair 4 "hi"
      && (p |> self.mapSecond std.String.toUpper) == self.pair 3 "HI"
      &&
        (
          p
          |> self.mapAll [
            (std.Integer.mul 2)
            std.String.length
          ]
        ) == self.pair 6 2
      && (p |> self.reverse) == self.pair "hi" 3
      &&
        (
          [
            1
            "a"
            true
          ]
          |> self.fromList
          |> self.reverse
        ) == {
          _0 = true;
          _1 = "a";
          _2 = 1;
        }
      && (self.curry ({ _0, _1 }: _0 + _1) 2 5) == 7
      && (self.uncurry (a: b: a + b) (self.pair 2 5)) == 7
      |> std.test.ok;
    getBangOutOfBoundsThrows = self.pair 1 2 |> self.get' 2 |> std.test.throws;
    mapAllWrongArityThrows = self.pair 1 2 |> self.mapAll [ (std.Integer.add 1) ] |> std.test.throws;
  }
  <|
    build std.List.empty
    // {
      empty = std.atom { };

      pair = _0: _1: { inherit _0 _1; };

      fromList =
        elements:
        elements
        |> std.List.toListWithKey
        |> std.List.map (
          { key, value }:
          {
            name = "_${std.Integer.display key}";
            inherit value;
          }
        )
        |> std.Attrs.fromEntries;

      toList =
        tuple:
        tuple |> std.Attrs.length |> std.List.generate (index: tuple."_${std.Integer.display index}");

      length = std.Attrs.length;

      first = { _0, ... }: _0;
      second = { _1, ... }: _1;
      third = { _2, ... }: _2;

      get = index: tuple: tuple |> std.Attrs.get "_${std.Integer.display index}";
      get' =
        index: tuple:
        tuple
        |> self.get index
        |> std.Option.expect' "std.Tuple.get': index ${std.Integer.display index} out of bounds";

      mapAt = index: fn: std.Attrs.update "_${std.Integer.display index}" fn;
      mapFirst = self.mapAt 0;
      mapSecond = self.mapAt 1;

      mapAll =
        std.document "Applies a list of functions pointwise across a tuple's elements (`tuple |> std.Tuple.mapAll [ f0 f1 ... ]`)."
        <| std.alias [
          "mapBoth"
          "split"
        ]
        <| std.Function.Contract (std.List std.Function) std.Function (
          fns:
          let
            tupleContract = fns |> std.List.fold self (acc: _: acc std.Any);
          in
          std.Function.Contract tupleContract tupleContract (
            tuple:
            tuple
            |> self.toList
            |> std.List.zipWith (value: fn: fn value) fns
            |> self.fromList
          )
        );

      reverse =
        std.document "Reverses a tuple's elements (for 2-tuples, swaps `_0` and `_1`)."
        <| std.alias [ "swap" ]
        <| (
          tuple:
          tuple
          |> self.toList
          |> std.List.reverse
          |> self.fromList
        );

      curry =
        fn: _0: _1:
        fn { inherit _0 _1; };
      uncurry = fn: { _0, _1 }: fn _0 _1;
    }
)
