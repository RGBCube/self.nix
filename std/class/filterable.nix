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
            pred = std.Value.abstract std.Callable;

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

        filterMap = std.Value.abstract std.Callable;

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
}
