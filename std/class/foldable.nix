{ std, ... }:
{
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
            f = std.Value.abstract std.Callable;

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
        fold = std.Value.abstract std.Callable;

        foldMap =
          std.meta { org.self.requires = std.Callable; }
          <| (
            M: f: ta:
            ta |> self.fold M.empty (acc: x: acc |> M.append (f x))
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
}
