{ std, ... }:
{
  std.Foldable =
    std.doc ''
      Foldable container trait (`fold` / `foldMap`), deriving `foldMap`, `foldMonoid`, `toList`, `length`, `isEmpty`, `any`, `all`, `contains`, `find`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          fold = std.Callable;
          foldMap = std.Callable;
        }
      )
      <| {
        fold = std.Callable;

        foldMap =
          std.test.law "foldable" (
            {
              values,
              f,
              ...
            }:
            {
              foldMapConsistency =
                values
                |> std.test.forAll "Foldable.foldMap" (
                  ta: (ta |> self.foldMap std.List (x: [ (f x) ])) == (ta |> self.toList |> std.List.map f)
                );
            }
          )
          <| (
            M: f: ta:
            ta |> self.fold M.empty (acc: x: acc |> M.append (f x))
          );

        foldMonoid = M: ta: ta |> self.foldMap M std.Function.id;
        toList = ta: ta |> self.fold std.List.empty (acc: x: acc ++ [ x ]);

        length =
          std.test.law "foldable" (
            {
              values,
              ...
            }:
            {
              lengthConsistency =
                values
                |> std.test.forAll "Foldable.length" (ta: (ta |> self.length) == (ta |> self.toList |> std.List.length));
            }
          )
          <| (ta: ta |> self.fold 0 (n: _: n + 1));

        isEmpty =
          std.test.law "foldable" (
            {
              values,
              ...
            }:
            {
              isEmptyConsistency =
                values
                |> std.test.forAll "Foldable.isEmpty" (ta: (ta |> self.isEmpty) == (ta |> self.toList |> std.List.isEmpty));
            }
          )
          <| (ta: ta |> self.fold true (_: _: false));

        any = pred: ta: ta |> self.fold false (acc: x: acc || pred x);
        all = pred: ta: ta |> self.fold true (acc: x: acc && pred x);
        contains = target: ta: ta |> self.any (std.cmp.eq target);
        find =
          pred: ta:
          ta
          |> self.fold std.Option.None (
            acc: x: if acc |> std.Value.lte std.Option.Some then acc else pred x |> std.Bool.thenSome x
          );
      }
    );
}
