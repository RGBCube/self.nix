{ std, ... }:
{
  std.Filterable =
    std.doc ''
      Filterable producer trait (`producer-`): `filterMap` (`fa |> filterMap f` where `f : a -> Option b`), deriving `compact`, `filter`, `partition`, and `partitionMap`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            F = self.target;
            pf = x: self.pred x |> std.Bool.thenSome (self.f x);
            pg = x: self.pred x |> std.Bool.thenSome (self.g x);
          in
          {
            producer- = std.test.specOf std.Producer;
            pred = std.Value.abstract std.Function;

            cases.std.Filterable = {
              conforms = F |> std.test.implements std.Filterable;
              identity =
                self.values
                |> std.test.forAll "std.Filterable.identity" (
                  v: (v |> F.filterMap std.Option.Some) |> std.cmp.eq v
                );
              mapConsistency =
                self.values
                |> std.test.forAll "std.Filterable.mapConsistency" (
                  v: (v |> F.filterMap (x: std.Option.Some (self.f x))) |> std.cmp.eq (v |> F.map self.f)
                );
              filterConsistency =
                self.values
                |> std.test.forAll "std.Filterable.filterConsistency" (
                  v:
                  (v |> F.filter self.pred) |> std.cmp.eq (v |> F.filterMap (x: self.pred x |> std.Bool.thenSome x))
                );
              compactConsistency =
                self.values
                |> std.test.forAll "std.Filterable.compactConsistency" (
                  v: (v |> F.map std.Option.Some |> F.compact) |> std.cmp.eq v
                );
              composition =
                self.values
                |> std.test.forAll "std.Filterable.composition" (
                  v:
                  (v |> F.filterMap (x: pg x |> std.Option.flatMap pf))
                  |> std.cmp.eq (v |> F.filterMap pg |> F.filterMap pf)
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

  std.Foldable =
    std.doc ''
      Foldable container trait (`fold` / `foldMap`), deriving `foldMap`, `foldReducible`, `toList`, `length`, `isEmpty`, `any`, `all`, `contains`, `find`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            F = self.target;
          in
          {
            spec- = std.test.Spec;
            f = std.Value.abstract std.Function;

            cases.std.Foldable = {
              conforms = F |> std.test.implements std.Foldable;
              foldMapConsistency =
                self.values
                |> std.test.forAll "std.Foldable.foldMap" (
                  ta:
                  (ta |> F.foldMap std.List (x: [ (self.f x) ])) |> std.cmp.eq (ta |> F.toList |> std.List.map self.f)
                );
              lengthConsistency =
                self.values
                |> std.test.forAll "std.Foldable.length" (
                  ta: (ta |> F.length) |> std.cmp.eq (ta |> F.toList |> std.List.length)
                );
              isEmptyConsistency =
                self.values
                |> std.test.forAll "std.Foldable.isEmpty" (
                  ta: (ta |> F.isEmpty) |> std.cmp.eq (ta |> F.toList |> std.List.isEmpty)
                );
            };
          }
        )
      )
      <| {
        fold = std.Value.abstract std.Function;

        foldMap =
          std.meta { org.self.requires = std.Function; }
          <| (
            M: f: ta:
            ta |> self.fold M.empty (acc: x: acc |> M.combine (f x))
          );

        foldReducible = M: ta: ta |> self.foldMap M std.Function.id;
        toList = ta: ta |> self.fold std.List.empty (acc: x: acc |> std.List.append [ x ]);
        length = ta: ta |> self.fold 0 (n: _: n |> std.Int.add 1);
        isEmpty = ta: ta |> self.fold true (_: _: false);
        any = pred: ta: ta |> self.fold false (acc: x: acc |> std.Bool.or (pred x));
        all = pred: ta: ta |> self.fold true (acc: x: acc |> std.Bool.and (pred x));
        contains = target: ta: ta |> self.any (std.cmp.eq target);
        find =
          pred: ta:
          ta |> self.fold std.Option.None (acc: x: acc |> std.Option.or (pred x |> std.Bool.thenSome x));
      }
    );

  std.Traversable =
    std.doc ''
      Traversable container trait (`producer-`, `foldable-`): `traverse` (`ta |> traverse A f`), deriving `sequence` and `forEach`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            Identity = {
              pure = std.Function.id;
              map = f: x: f x;
              apply = x: f: f x;
            };
          in
          {
            producer- = std.test.specOf std.Producer;
            foldable- = std.test.specOf std.Foldable;

            cases.std.Traversable = {
              conforms = self.target |> std.test.implements std.Traversable;
              identity =
                self.values
                |> std.test.forAll "std.Traversable.identity" (
                  ta: (ta |> self.target.traverse Identity Identity.pure) |> std.cmp.eq (Identity.pure ta)
                );
            };
          }
        )
      )
      <| {
        producer- = std.Producer;
        foldable- = std.Foldable;

        traverse = std.Value.abstract std.Function;
        sequence = A: self.traverse A std.Function.id;
        forEach =
          A: ta: f:
          ta |> self.traverse A f;
      }
    );
}
