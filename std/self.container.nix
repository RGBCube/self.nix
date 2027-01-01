{ std }:
let
  stateApplicable = {
    pure = value: state: {
      _0 = state;
      _1 = value;
    };
    map =
      fn: action: state:
      let
        res = action state;
      in
      {
        inherit (res) _0;
        _1 = fn res._1;
      };
    apply =
      argAction: fnAction: state:
      let
        r1 = fnAction state;
        r2 = argAction r1._0;
      in
      {
        inherit (r2) _0;
        _1 = r1._1 r2._1;
      };
  };
in
{
  Filterable =
    std.document ''
      Filterable producer (`producer-`): `filterMap` (`container |> filterMap fn` where `fn : value -> Option result`), deriving `compact`, `filter`, `partition`, and `partitionMap`.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          producer- = std.test.of' std.Producer;
          pred = std.Contract.abstract std.Function;
          __filterFn1 = value: self.pred value |> std.Bool.thenSome (self.fn1 value);
          __filterFn2 = value: self.pred value |> std.Bool.thenSome (self.fn2 value);

          cases.std.Filterable = {
            implements = self.target |> std.test.implements std.Filterable;
            identity =
              self.values
              |> std.test.forAll "std.Filterable.identity" (
                value: value |> self.target.filterMap std.Option.Some |> std.cmp.eq value
              );
            mapConsistency =
              self.values
              |> std.test.forAll "std.Filterable.mapConsistency" (
                value:
                value
                |> self.target.filterMap (item: std.Option.Some (self.fn1 item))
                |> std.cmp.eq (value |> self.target.map self.fn1)
              );
            filterConsistency =
              self.values
              |> std.test.forAll "std.Filterable.filterConsistency" (
                value:
                value
                |> self.target.filter self.pred
                |> std.cmp.eq (value |> self.target.filterMap (item: self.pred item |> std.Bool.thenSome item))
              );
            compactConsistency =
              self.values
              |> std.test.forAll "std.Filterable.compactConsistency" (
                value:
                value
                |> self.target.map std.Option.Some
                |> self.target.compact
                |> std.cmp.eq value
              );
            composition =
              self.values
              |> std.test.forAll "std.Filterable.composition" (
                value:
                value
                |> self.target.filterMap (item: self.__filterFn2 item |> std.Option.flatMap self.__filterFn1)
                |> std.cmp.eq (
                  value |> self.target.filterMap self.__filterFn2 |> self.target.filterMap self.__filterFn1
                )
              );
          };
        })
      )
      <| {
        producer- = std.Producer;

        filterMap = std.alias [ "mapMaybe" ] <| std.Contract.abstract std.Function;

        compact =
          std.alias [
            "catMaybes"
            "flatten"
          ]
          <| (container: container |> self.filterMap std.Function.id);

        filter = pred: container: container |> self.filterMap (item: pred item |> std.Bool.thenSome item);

        partition = pred: container: {
          matched = container |> self.filter pred;
          rest = container |> self.filter (item: pred item |> std.Bool.not);
        };

        partitionMap =
          std.alias [ "partitionEithers" ]
          <| (fn: container: {
            ok = container |> self.filterMap (item: fn item |> std.Result.toOption);
            err = container |> self.filterMap (item: fn item |> std.Result.toOptionErr);
          });
      }
    );

  KeyedFilterable =
    std.document ''
      Keyed filterable container (`filterable-`): `filterMapWithKey` (`container |> filterMapWithKey fn` where `fn : key -> value -> Option result`), deriving `filterMap`, `filterWithKey`, `filterKeys`, `partitionWithKey`, and `partitionMapWithKey`.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          filterable- = std.test.of' std.Filterable;

          cases.std.KeyedFilterable = {
            implements = self.target |> std.test.implements std.KeyedFilterable;
            identity =
              self.values
              |> std.test.forAll "std.KeyedFilterable.identity" (
                container: container |> self.target.filterMapWithKey (_: std.Option.Some) |> std.cmp.eq container
              );
            filterMapConsistency =
              self.values
              |> std.test.forAll "std.KeyedFilterable.filterMap" (
                container:
                container
                |> self.target.filterMapWithKey (_: self.__filterFn1)
                |> std.cmp.eq (container |> self.target.filterMap self.__filterFn1)
              );
            filterWithKeyConsistency =
              self.values
              |> std.test.forAll "std.KeyedFilterable.filterWithKey" (
                container:
                container
                |> self.target.filterWithKey (_: self.pred)
                |> std.cmp.eq (container |> self.target.filter self.pred)
              );
            filterKeysConsistency =
              self.values
              |> std.test.forAll "std.KeyedFilterable.filterKeys" (
                container: container |> self.target.filterKeys (std.Function.const true) |> std.cmp.eq container
              );
          };
        })
      )
      <| {
        filterable- = std.Filterable;

        filterMapWithKey = std.Contract.abstract std.Function;
        filterMap = fn: container: container |> self.filterMapWithKey (_: fn);

        filterWithKey =
          pred: container:
          container |> self.filterMapWithKey (key: item: pred key item |> std.Bool.thenSome item);

        filterKeys = pred: container: container |> self.filterWithKey (key: _: pred key);

        partitionWithKey = pred: container: {
          matched = container |> self.filterWithKey pred;
          rest = container |> self.filterWithKey (key: item: pred key item |> std.Bool.not);
        };

        partitionMapWithKey = fn: container: {
          ok = container |> self.filterMapWithKey (key: item: fn key item |> std.Result.toOption);
          err = container |> self.filterMapWithKey (key: item: fn key item |> std.Result.toOptionErr);
        };
      }
    );

  Foldable =
    std.metadata {
      std.document = "Foldable container (`fold` / `foldMap`), deriving `foldMap`, `foldReducible`, `toList`, `length`, `isEmpty`, `single`, `single'`, `any`, `all`, `contains`, `findMap`, `findMap'`, `find`, `find'`, `findLast`, `findLast'`, `count`, `reduce`, `reduce'`, `minBy`, `minBy'`, `minOn`, `minOn'`, `maxBy`, `maxBy'`, `maxOn`, `maxOn'`, `min`, `min'`, `max`, `max'`.";
    }
    <| std.define (
      self:
      std.metadata {
        std.test = std.define (self: {
          test- = std.Test;
          fn1 = std.Contract.abstract std.Function;

          cases.std.Foldable = {
            implements = self.target |> std.test.implements std.Foldable;
            foldMapConsistency =
              self.values
              |> std.test.forAll "std.Foldable.foldMap" (
                container:
                container
                |> self.target.foldMap std.List (item: [ (self.fn1 item) ])
                |> std.cmp.eq (container |> self.target.toList |> std.List.map self.fn1)
              );
            lengthConsistency =
              self.values
              |> std.test.forAll "std.Foldable.length" (
                container:
                container |> self.target.length |> std.cmp.eq (container |> self.target.toList |> std.List.length)
              );
            isEmptyConsistency =
              self.values
              |> std.test.forAll "std.Foldable.isEmpty" (
                container:
                container |> self.target.isEmpty |> std.cmp.eq (container |> self.target.toList |> std.List.isEmpty)
              );
          };
        });
      }
      <| {
        fold =
          std.alias [
            "foldl"
            "foldl'"
            "inject"
          ]
          <| std.Contract.abstract std.Function;

        foldMap =
          std.contract std.Function
          <| (
            reducible: fn: container:
            container |> self.fold reducible.empty (acc: item: acc |> reducible.combine (fn item))
          );

        foldReducible = reducible: container: container |> self.foldMap reducible std.Function.id;
        toList =
          std.alias [ "collect" ]
          <| (container: container |> self.fold std.List.empty (acc: item: acc |> std.List.append [ item ]));
        length =
          std.alias [
            "len"
            "size"
          ]
          <| (container: container |> self.fold 0 (count: _: count |> std.Integer.add 1));
        isEmpty = container: container |> self.fold true (_: _: false);
        single =
          std.alias [
            "only"
            "exactlyOne"
            "singleOrNull"
          ]
          <| (
            container:
            container
            |>
              self.fold
                {
                  count = 0;
                  value = std.Option.None;
                }
                (
                  acc: item: {
                    count = acc.count |> std.Integer.add 1;
                    value = acc.count == 0 |> std.Bool.branch (std.Option.Some item) std.Option.None;
                  }
                )
            |> ({ count, value }: count == 1 |> std.Bool.branch value std.Option.None)
          );
        single' =
          container:
          container |> self.single |> std.Option.expect' "std.Foldable.single': expected exactly one element";
        any = pred: container: container |> self.fold false (acc: item: acc |> std.Bool.or (pred item));
        all = pred: container: container |> self.fold true (acc: item: acc |> std.Bool.and (pred item));
        contains =
          std.alias [
            "elem"
            "includes"
          ]
          <| (target: container: container |> self.any (std.cmp.eq target));
        findMap =
          std.alias [
            "findFirst"
            "firstJust"
          ]
          <| (
            fn: container: container |> self.fold std.Option.None (acc: item: acc |> std.Option.or (fn item))
          );
        findMap' =
          fn: container:
          container |> self.findMap fn |> std.Option.expect' "std.Foldable.findMap': no matching element";
        find = pred: container: container |> self.findMap (std.Option.takeIfBy pred);
        find' =
          pred: container:
          container |> self.find pred |> std.Option.expect' "std.Foldable.find': no matching element";
        findLast =
          std.alias [ "rfind" ]
          <| (
            pred: container:
            container
            |> self.fold std.Option.None (acc: item: pred item |> std.Bool.branch (std.Option.Some item) acc)
          );
        findLast' =
          pred: container:
          container |> self.findLast pred |> std.Option.expect' "std.Foldable.findLast': no matching element";
        count =
          pred: container:
          container |> self.fold 0 (acc: item: acc |> std.Function.applyIf (pred item) (std.Integer.add 1));
        reduce =
          fn: container:
          container
          |> self.fold std.Option.None (
            acc: item: acc |> std.Option.mapOr (std.Option.Some item) (prev: std.Option.Some (fn prev item))
          );
        reduce' =
          fn: container:
          container |> self.reduce fn |> std.Option.expect' "std.Foldable.reduce': empty container";
        minBy =
          lt: container: container |> self.reduce (best: item: lt item best |> std.Bool.branch item best);
        minBy' =
          lt: container:
          container |> self.minBy lt |> std.Option.expect' "std.Foldable.minBy': empty container";
        minOn =
          std.alias [
            "minByKey"
            "minimumOn"
          ]
          <| (key: container: container |> self.minBy (left: right: key left |> std.cmp.lt (key right)));
        minOn' =
          key: container:
          container |> self.minOn key |> std.Option.expect' "std.Foldable.minOn': empty container";
        maxBy =
          lt: container: container |> self.reduce (best: item: lt best item |> std.Bool.branch item best);
        maxBy' =
          lt: container:
          container |> self.maxBy lt |> std.Option.expect' "std.Foldable.maxBy': empty container";
        maxOn =
          std.alias [
            "maxByKey"
            "maximumOn"
          ]
          <| (key: container: container |> self.maxBy (left: right: key left |> std.cmp.lt (key right)));
        maxOn' =
          key: container:
          container |> self.maxOn key |> std.Option.expect' "std.Foldable.maxOn': empty container";
        min = container: container |> self.minBy (left: right: left |> std.cmp.lt right);
        min' = container: container |> self.min |> std.Option.expect' "std.Foldable.min': empty container";
        max = container: container |> self.maxBy (left: right: left |> std.cmp.lt right);
        max' = container: container |> self.max |> std.Option.expect' "std.Foldable.max': empty container";
      }
    );

  KeyedFoldable =
    std.document ''
      Keyed foldable container (`foldable-`): `foldWithKey` (`container |> foldWithKey init (acc: key: value: ...)`), deriving `fold`, `foldMapWithKey`, `toListWithKey`, `anyWithKey`, `allWithKey`, `findMapWithKey`, `findMapWithKey'`, `findWithKey`, `findWithKey'`, `findKey`, `findKey'`, `findKeyLast`, `findKeyLast'`, `keyOf`, `keyOf'`, and `countWithKey`.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          foldable- = std.test.of' std.Foldable;

          cases.std.KeyedFoldable = {
            implements = self.target |> std.test.implements std.KeyedFoldable;
            toListWithKeyConsistency =
              self.values
              |> std.test.forAll "std.KeyedFoldable.toListWithKey" (
                container:
                container
                |> self.target.toListWithKey
                |> std.List.map ({ value, ... }: value)
                |> std.cmp.eq (container |> self.target.toList)
              );
            keyedFoldsConsistency =
              self.values
              |> std.test.forAll "std.KeyedFoldable.keyedFolds" (
                container:
                (container |> self.target.anyWithKey (_: std.Function.const true))
                == (container |> self.target.any (std.Function.const true))
                &&
                  (container |> self.target.allWithKey (_: std.Function.const true))
                  == (container |> self.target.all (std.Function.const true))
                &&
                  (container |> self.target.countWithKey (_: std.Function.const true))
                  == (container |> self.target.length)
                &&
                  (
                    container
                    |> self.target.findWithKey (_: std.Function.const true)
                    |> std.Option.map ({ value, ... }: value)
                  ) == (container |> self.target.find (std.Function.const true))
              );
          };
        })
      )
      <| {
        foldable- = std.Foldable;

        foldWithKey = std.Contract.abstract std.Function;
        fold =
          init: fn: container:
          container |> self.foldWithKey init (acc: _: fn acc);

        foldMapWithKey =
          reducible: transform: container:
          container
          |> self.foldWithKey reducible.empty (
            acc: key: value:
            acc |> reducible.combine (transform key value)
          );

        toListWithKey =
          container:
          container
          |> self.foldWithKey std.List.empty (
            acc: key: value:
            acc |> std.List.append [ { inherit key value; } ]
          );

        anyWithKey =
          pred: container:
          container
          |> self.foldWithKey false (
            acc: key: value:
            acc |> std.Bool.or (pred key value)
          );

        allWithKey =
          pred: container:
          container
          |> self.foldWithKey true (
            acc: key: value:
            acc |> std.Bool.and (pred key value)
          );

        findMapWithKey =
          fn: container:
          container
          |> self.foldWithKey std.Option.None (
            acc: key: value:
            acc |> std.Option.or (fn key value)
          );

        findMapWithKey' =
          fn: container:
          container
          |> self.findMapWithKey fn
          |> std.Option.expect' "std.KeyedFoldable.findMapWithKey': no matching element";

        findWithKey =
          pred: container:
          container
          |> self.findMapWithKey (key: value: pred key value |> std.Bool.thenSome { inherit key value; });

        findWithKey' =
          pred: container:
          container
          |> self.findWithKey pred
          |> std.Option.expect' "std.KeyedFoldable.findWithKey': no matching element";

        findKey =
          std.alias [
            "findIndex"
            "position"
          ]
          <| (pred: container: container |> self.findWithKey (_: pred) |> std.Option.map ({ key, ... }: key));

        findKey' =
          pred: container:
          container
          |> self.findKey pred
          |> std.Option.expect' "std.KeyedFoldable.findKey': no matching element";

        findKeyLast =
          std.alias [
            "findIndexLast"
            "rposition"
          ]
          <| (
            pred: container:
            container
            |> self.foldWithKey std.Option.None (
              acc: key: value:
              pred value |> std.Bool.branch (std.Option.Some key) acc
            )
          );

        findKeyLast' =
          pred: container:
          container
          |> self.findKeyLast pred
          |> std.Option.expect' "std.KeyedFoldable.findKeyLast': no matching element";

        keyOf =
          std.alias [
            "indexOf"
            "elemIndex"
          ]
          <| (target: container: container |> self.findKey (std.cmp.eq target));

        keyOf' =
          target: container:
          container |> self.keyOf target |> std.Option.expect' "std.KeyedFoldable.keyOf': element not found";

        countWithKey =
          pred: container:
          container
          |> self.foldWithKey 0 (
            acc: key: value:
            acc |> std.Function.applyIf (pred key value) (std.Integer.add 1)
          );
      }
    );

  Traversable =
    std.document ''
      Traversable container (`producer-`, `foldable-`): `traverse` (`container |> traverse applicable transform`), deriving `sequence` and `mapAcc`.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          producer- = std.test.of' std.Producer;
          foldable- = std.test.of' std.Foldable;

          cases.std.Traversable = {
            implements = self.target |> std.test.implements std.Traversable;
            identity =
              self.values
              |> std.test.forAll "std.Traversable.identity" (
                container:
                container |> self.target.traverse std.Id std.Id.pure |> std.cmp.eq (std.Id.pure container)
              );
            mapAccCountConsistency =
              self.values
              |> std.test.forAll "std.Traversable.mapAcc" (
                container:
                (
                  container
                  |> self.target.mapAcc 0 (
                    acc: value: {
                      _0 = acc |> std.Integer.add 1;
                      _1 = self.fn1 value;
                    }
                  )
                ) == {
                  _0 = container |> self.target.length;
                  _1 = container |> self.target.map self.fn1;
                }
              );
          };
        })
      )
      <| {
        producer- = std.Producer;
        foldable- = std.Foldable;

        traverse =
          std.alias [
            "for"
            "forEach"
          ]
          <| std.Contract.abstract std.Function;
        sequence = applicable: self.traverse applicable std.Function.id;
        mapAcc =
          std.document "Stateful left-to-right map (`container |> mapAcc init (acc: value: { _0 = nextAcc; _1 = mapped; })`), returning `{ _0 = finalAcc; _1 = mappedContainer; }`."
          <| std.alias [
            "mapAccum"
            "mapAccumL"
          ]
          <| (
            init: fn: container:
            (container |> self.traverse stateApplicable (value: state: fn state value)) init
          );
      }
    );

  KeyedTraversable =
    std.document ''
      Keyed traversable container (`traversable-`, `keyedFoldable-`): `traverseWithKey` (`container |> traverseWithKey applicable transform`), deriving `traverse`, `mapWithKey`, `map`, `mapAccWithKey`, `foldMapWithKey`, `toListWithKey`, `foldWithKey`, and all `KeyedFoldable` / `Foldable` / `Producer` ops.
    ''
    <| std.define (
      self:
      std.test (
        std.define (self: {
          traversable- = std.test.of' std.Traversable;
          keyedFoldable- = std.test.of' std.KeyedFoldable;

          cases.std.KeyedTraversable = {
            implements = self.target |> std.test.implements std.KeyedTraversable;
            identity =
              self.values
              |> std.test.forAll "std.KeyedTraversable.identity" (
                container:
                container
                |> self.target.traverseWithKey std.Id (_: std.Id.pure)
                |> std.cmp.eq (std.Id.pure container)
              );
            mapWithKeyConsistency =
              self.values
              |> std.test.forAll "std.KeyedTraversable.mapWithKey" (
                container:
                container
                |> self.target.mapWithKey (_: self.fn1)
                |> std.cmp.eq (container |> self.target.map self.fn1)
              );
          };
        })
      )
      <| {
        traversable- = std.Traversable;
        keyedFoldable- = std.KeyedFoldable;

        traverseWithKey = std.Contract.abstract std.Function;
        traverse = applicable: transform: self.traverseWithKey applicable (_: transform);

        mapWithKey = transform: container: container |> self.traverseWithKey std.Id transform;
        map = fn: self.mapWithKey (_: fn);

        mapAccWithKey =
          std.document "Keyed stateful left-to-right map (`container |> mapAccWithKey init (acc: key: value: { _0 = nextAcc; _1 = mapped; })`)."
          <| (
            init: fn: container:
            (
              container
              |> self.traverseWithKey stateApplicable (
                key: value: state:
                fn state key value
              )
            )
              init
          );

        foldMapWithKey =
          reducible: transform: container:
          container |> self.traverseWithKey (std.Const.withReducible reducible) transform;

        toListWithKey =
          container: container |> self.foldMapWithKey std.List (key: value: [ { inherit key value; } ]);

        foldWithKey =
          init: reducer: container:
          container |> self.toListWithKey |> std.List.fold init (acc: { key, value }: reducer acc key value);
      }
    );
}
