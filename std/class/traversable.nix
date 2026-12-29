{ std, ... }:
{
  std.Traversable =
    std.doc ''
      Traversable container trait (`functor-`, `foldable-`): `traverse` (`ta |> traverse A f`), deriving `sequence` and `forEach`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        functor- = std.Functor;
        foldable- = std.Foldable;

        traverse =
          std.test.law "traversable" (
            let
              Identity = {
                pure = std.Function.id;
                map = f: x: f x;
                ap = x: f: f x;
              };
            in
            {
              values,
              ...
            }:
            {
              identity =
                values
                |> std.test.forAll "Traversable.identity" (
                  ta: (ta |> self.traverse Identity Identity.pure) == Identity.pure ta
                );
            }
          )
          <| std.Value.abstract std.Callable;

        sequence = A: self.traverse A std.Function.id;
        forEach =
          A: ta: f:
          ta |> self.traverse A f;
      }
    );
}
