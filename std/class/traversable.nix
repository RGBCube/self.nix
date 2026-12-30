{ std, ... }:
{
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

        traverse = std.Value.abstract std.Callable;
        sequence = A: self.traverse A std.Function.id;
        forEach =
          A: ta: f:
          ta |> self.traverse A f;
      }
    );
}
