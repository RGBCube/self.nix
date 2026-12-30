{ std, ... }:
{
  Filterable =
    std.document ''
      Filterable producer trait (`producer-`): `filterMap` (`container |> filterMap fn` where `fn : value -> Option result`), deriving `compact`, `filter`, `partition`, and `partitionMap`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
            filterFn1 = value: self.pred value |> std.Bool.thenSome (self.fn1 value);
            filterFn2 = value: self.pred value |> std.Bool.thenSome (self.fn2 value);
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
                  (value |> target.filterMap (item: std.Option.Some (self.fn1 item)))
                  |> std.cmp.eq (value |> target.map self.fn1)
                );
              filterConsistency =
                self.values
                |> std.test.forAll "std.Filterable.filterConsistency" (
                  value:
                  (value |> target.filter self.pred)
                  |> std.cmp.eq (value |> target.filterMap (item: self.pred item |> std.Bool.thenSome item))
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
                  (value |> target.filterMap (item: filterFn2 item |> std.Option.flatMap filterFn1))
                  |> std.cmp.eq (value |> target.filterMap filterFn2 |> target.filterMap filterFn1)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;

        filterMap = std.Value.abstract std.Function;

        compact = container: container |> self.filterMap std.Function.id;

        filter = pred: container: container |> self.filterMap (item: pred item |> std.Bool.thenSome item);

        partition = pred: container: {
          matched = container |> self.filter pred;
          rest = container |> self.filter (item: pred item |> std.Bool.not);
        };

        partitionMap = fn: container: {
          ok = container |> self.filterMap (item: fn item |> std.Result.toOption);
          err = container |> self.filterMap (item: fn item |> std.Result.toOptionErr);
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
            fn1 = std.Value.abstract std.Function;

            cases.std.Foldable = {
              conforms = target |> std.test.implements std.Foldable;
              foldMapConsistency =
                self.values
                |> std.test.forAll "std.Foldable.foldMap" (
                  container:
                  (container |> target.foldMap std.List (item: [ (self.fn1 item) ]))
                  |> std.cmp.eq (container |> target.toList |> std.List.map self.fn1)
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
            reducible: fn: container:
            container |> self.fold reducible.empty (acc: item: acc |> reducible.combine (fn item))
          );

        foldReducible = reducible: container: container |> self.foldMap reducible std.Function.id;
        toList = container: container |> self.fold std.List.empty (acc: item: acc |> std.List.append [ item ]);
        length = container: container |> self.fold 0 (count: _: count |> std.Integer.add 1);
        isEmpty = container: container |> self.fold true (_: _: false);
        any = pred: container: container |> self.fold false (acc: item: acc |> std.Bool.or (pred item));
        all = pred: container: container |> self.fold true (acc: item: acc |> std.Bool.and (pred item));
        contains = target: container: container |> self.any (std.cmp.eq target);
        find =
          pred: container:
          container
          |> self.fold std.Option.None (acc: item: acc |> std.Option.or (pred item |> std.Bool.thenSome item));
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
      Indexed traversable container trait (`traversable-`): `itraverse` (`container |> itraverse applicable transform`), deriving `traverse`, `imap`, `ifoldMap`, `ifold`, and `itoList`.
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
                  (container |> target.itraverse std.Id (_: std.Id.pure))
                  |> std.cmp.eq (std.Id.pure container)
                );
              imapConsistency =
                self.values
                |> std.test.forAll "std.IndexedTraversable.imap" (
                  container:
                  (container |> target.imap (_: self.fn1)) |> std.cmp.eq (container |> target.map self.fn1)
                );
              itoListConsistency =
                self.values
                |> std.test.forAll "std.IndexedTraversable.itoList" (
                  container:
                  (container |> target.itoList |> std.List.map ({ value, ... }: value))
                  |> std.cmp.eq (container |> target.toList)
                );
            };
          }
        )
      )
      <| {
        traversable- = std.Traversable;

        itraverse = std.Value.abstract std.Function;
        traverse = applicable: transform: self.itraverse applicable (_: transform);

        imap = transform: container: container |> self.itraverse std.Id transform;

        ifoldMap =
          reducible: transform: container:
          container |> self.itraverse (std.Const reducible) transform;

        itoList = self.ifoldMap std.List (index: value: [ { inherit index value; } ]);

        ifold =
          init: reducer: container:
          container
          |> self.itoList
          |> std.List.fold init (acc: { index, value }: reducer acc index value);
      }
    );
}
