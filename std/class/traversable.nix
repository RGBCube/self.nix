{ std, ... }:
{
  std.Traversable =
    std.doc ''
      Traversable container trait (`functor-`, `foldable-`): `traverse` (`ta |> traverse A f`), deriving `sequence` and `forEach`.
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
              ap = x: f: f x;
            };
          in
          {
            functor- = std.test.specOf std.Functor;
            foldable- = std.test.specOf std.Foldable;

            cases.std.Traversable = {
              conforms = self.target |> std.test.implements std.Traversable;
              identity =
                self.values
                |> std.test.forAll "std.Traversable.identity" (
                  ta: (ta |> self.target.traverse Identity Identity.pure) == Identity.pure ta
                );
            };
          }
        )
      )
      <| {
        functor- = std.Functor;
        foldable- = std.Foldable;

        traverse = std.Value.abstract std.Callable;
        sequence = A: self.traverse A std.Function.id;
        forEach =
          A: ta: f:
          ta |> self.traverse A f;
      }
    );
}
