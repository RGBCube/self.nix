{ std, ... }:
{
  std.Foldable =
    std.doc ''
      Foldable container class (`fold` / `foldMap`), deriving `foldMap`, `foldMonoid`, `toList`, `length`, `isEmpty`, `any`, `all`, `contains`, `find`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        type- = std.Type.OpenStruct {
          fold = std.Callable;
          foldMap = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `foldMap`, `foldMonoid`, `toList`, `length`, `isEmpty`, `any`, `all`, `contains`, `find` from `self.fold`."
          <| std.object (
            { self, std, ... }:
            {
              foldMap = std.order.early (
                M: f: ta:
                ta |> self.fold M.empty (acc: x: acc |> M.append (f x))
              );
              foldMonoid = std.order.early (M: ta: ta |> self.foldMap M std.trivial.id);
              toList = std.order.early (ta: ta |> self.fold std.List.empty (acc: x: acc ++ [ x ]));
              length = std.order.early (ta: ta |> self.fold 0 (n: _: n + 1));
              isEmpty = std.order.early (ta: ta |> self.fold true (_: _: false));
              any = std.order.early (pred: ta: ta |> self.fold false (acc: x: acc || pred x));
              all = std.order.early (pred: ta: ta |> self.fold true (acc: x: acc && pred x));
              contains = std.order.early (target: ta: ta |> self.any (std.cmp.eq target));
              find = std.order.early (
                pred: ta:
                ta
                |> self.fold std.Option.None (
                  acc: x: if acc |> std.Type.memberOf std.Option.Some then acc else pred x |> std.Bool.thenSome x
                )
              );
            }
          );

        laws =
          std.doc
            "Foldable coherence laws (conformance, `foldMap`/`toList`, `length`, `isEmpty` consistency)."
            (
              F:
              {
                values,
                f,
              }:
              {
                conforms = F |> std.test.implements self;
                foldMapConsistency =
                  values
                  |> std.test.forAll "Foldable.foldMap" (
                    ta: (ta |> F.foldMap std.List (x: [ (f x) ])) == (ta |> F.toList |> std.List.map f)
                  );
                lengthConsistency =
                  values |> std.test.forAll "Foldable.length" (ta: F.length ta == std.List.length (F.toList ta));
                isEmptyConsistency =
                  values |> std.test.forAll "Foldable.isEmpty" (ta: F.isEmpty ta == std.List.isEmpty (F.toList ta));
              }
            );
      }
    );
}
