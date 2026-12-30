{ std, ... }:
{
  Filterable =
    std.document ''
      Filterable producer trait (`producer-`): `filterMap` (`fa |> filterMap f` where `f : a -> Option b`), deriving `compact`, `filter`, `partition`, and `partitionMap`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
            pf = x: self.pred x |> std.Bool.thenSome (self.f x);
            pg = x: self.pred x |> std.Bool.thenSome (self.g x);
          in
          {
            producer- = (std.metadataOf std.Producer).std.test.spec;
            pred = std.Value.abstract std.Function;

            cases.std.Filterable = {
              conforms = target |> std.test.implements std.Filterable;
              identity =
                self.values
                |> std.test.forAll "std.Filterable.identity" (
                  value: (value |> target.filterMap std.Option.Some) |> std.cmp.eq value
                );
              mapConsistency =
                self.values
                |> std.test.forAll "std.Filterable.mapConsistency" (
                  value:
                  (value |> target.filterMap (x: std.Option.Some (self.f x)))
                  |> std.cmp.eq (value |> target.map self.f)
                );
              filterConsistency =
                self.values
                |> std.test.forAll "std.Filterable.filterConsistency" (
                  value:
                  (value |> target.filter self.pred)
                  |> std.cmp.eq (value |> target.filterMap (x: self.pred x |> std.Bool.thenSome x))
                );
              compactConsistency =
                self.values
                |> std.test.forAll "std.Filterable.compactConsistency" (
                  value: (value |> target.map std.Option.Some |> target.compact) |> std.cmp.eq value
                );
              composition =
                self.values
                |> std.test.forAll "std.Filterable.composition" (
                  value:
                  (value |> target.filterMap (x: pg x |> std.Option.flatMap pf))
                  |> std.cmp.eq (value |> target.filterMap pg |> target.filterMap pf)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;

        filterMap = std.Value.abstract std.Function;

        compact = xs: xs |> self.filterMap std.Function.id;

        filter = pred: xs: xs |> self.filterMap (x: pred x |> std.Bool.thenSome x);

        partition = pred: xs: {
          matched = xs |> self.filter pred;
          rest = xs |> self.filter (x: pred x |> std.Bool.not);
        };

        partitionMap = f: xs: {
          ok = xs |> self.filterMap (x: f x |> std.Result.toOption);
          err = xs |> self.filterMap (x: f x |> std.Result.toOptionErr);
        };
      }
    );

  Foldable =
    std.document ''
      Foldable container trait (`fold` / `foldMap`), deriving `foldMap`, `foldReducible`, `toList`, `length`, `isEmpty`, `any`, `all`, `contains`, `find`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            f = std.Value.abstract std.Function;

            cases.std.Foldable = {
              conforms = target |> std.test.implements std.Foldable;
              foldMapConsistency =
                self.values
                |> std.test.forAll "std.Foldable.foldMap" (
                  container:
                  (container |> target.foldMap std.List (x: [ (self.f x) ]))
                  |> std.cmp.eq (container |> target.toList |> std.List.map self.f)
                );
              lengthConsistency =
                self.values
                |> std.test.forAll "std.Foldable.length" (
                  container:
                  (container |> target.length) |> std.cmp.eq (container |> target.toList |> std.List.length)
                );
              isEmptyConsistency =
                self.values
                |> std.test.forAll "std.Foldable.isEmpty" (
                  container:
                  (container |> target.isEmpty) |> std.cmp.eq (container |> target.toList |> std.List.isEmpty)
                );
            };
          }
        )
      )
      <| {
        fold = std.Value.abstract std.Function;

        foldMap =
          std.metadata { std.Value.requires = std.Function; }
          <| (
            reducible: f: container:
            container |> self.fold reducible.empty (acc: x: acc |> reducible.combine (f x))
          );

        foldReducible = reducible: container: container |> self.foldMap reducible std.Function.id;
        toList = container: container |> self.fold std.List.empty (acc: x: acc |> std.List.append [ x ]);
        length = container: container |> self.fold 0 (count: _: count |> std.Integer.add 1);
        isEmpty = container: container |> self.fold true (_: _: false);
        any = pred: container: container |> self.fold false (acc: x: acc |> std.Bool.or (pred x));
        all = pred: container: container |> self.fold true (acc: x: acc |> std.Bool.and (pred x));
        contains = target: container: container |> self.any (std.cmp.eq target);
        find =
          pred: container:
          container
          |> self.fold std.Option.None (acc: x: acc |> std.Option.or (pred x |> std.Bool.thenSome x));
      }
    );

  Traversable =
    std.document ''
      Traversable container trait (`producer-`, `foldable-`): `traverse` (`container |> traverse applicable transform`), deriving `sequence` and `forEach`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            producer- = (std.metadataOf std.Producer).std.test.spec;
            foldable- = (std.metadataOf std.Foldable).std.test.spec;

            cases.std.Traversable = {
              conforms = target |> std.test.implements std.Traversable;
              identity =
                self.values
                |> std.test.forAll "std.Traversable.identity" (
                  container: (container |> target.traverse std.Id std.Id.pure) |> std.cmp.eq (std.Id.pure container)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;
        foldable- = std.Foldable;

        traverse = std.Value.abstract std.Function;
        sequence = applicable: self.traverse applicable std.Function.id;
        forEach =
          applicable: container: transform:
          container |> self.traverse applicable transform;
      }
    );

  IndexedTraversable =
    std.document ''
      Indexed traversable container trait (`traversable-`): `traverseWithIndex` (`container |> traverseWithIndex applicable transform`), deriving `traverse`, `mapWithIndex`, `foldMapWithIndex`, `foldWithIndex`, and `toIndexedList`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            traversable- = (std.metadataOf std.Traversable).std.test.spec;

            cases.std.IndexedTraversable = {
              conforms = target |> std.test.implements std.IndexedTraversable;
              identity =
                self.values
                |> std.test.forAll "std.IndexedTraversable.identity" (
                  container:
                  (container |> target.traverseWithIndex std.Id (_: std.Id.pure))
                  |> std.cmp.eq (std.Id.pure container)
                );
              mapWithIndexConsistency =
                self.values
                |> std.test.forAll "std.IndexedTraversable.mapWithIndex" (
                  container:
                  (container |> target.mapWithIndex (_: self.f)) |> std.cmp.eq (container |> target.map self.f)
                );
              toIndexedListConsistency =
                self.values
                |> std.test.forAll "std.IndexedTraversable.toIndexedList" (
                  container:
                  (container |> target.toIndexedList |> std.List.map ({ value, ... }: value))
                  |> std.cmp.eq (container |> target.toList)
                );
            };
          }
        )
      )
      <| {
        traversable- = std.Traversable;

        traverseWithIndex = std.Value.abstract std.Function;
        traverse = applicable: transform: self.traverseWithIndex applicable (_: transform);

        mapWithIndex = transform: container: container |> self.traverseWithIndex std.Id transform;

        foldMapWithIndex =
          reducible: transform: container:
          container |> self.traverseWithIndex (std.Const reducible) transform;

        toIndexedList = self.foldMapWithIndex std.List (index: value: [ { inherit index value; } ]);

        foldWithIndex =
          initial: reducer: container:
          container
          |> self.toIndexedList
          |> std.List.fold initial (accumulator: { index, value }: reducer accumulator index value);
      }
    );
}
