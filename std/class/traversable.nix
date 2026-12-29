{ std, ... }:
{
  std.Traversable =
    std.doc ''
      Traversable container class (`⊑ std.Functor & std.Foldable`): `traverse` (`ta |> traverse A f`), deriving `sequence` and `forEach`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- =
          std.Functor
          |> std.Value.meet std.Foldable
          |> std.Value.meet (
            std.Value.OpenStruct {
              traverse = std.Callable;
            }
          );

        Trait =
          std.doc "Self trait deriving `sequence` and `forEach` from `self.traverse`."
          <| std.object (
            { self, std, ... }:
            {
              functor- = std.Functor.Trait;
              foldable- = std.Foldable.Trait;

              sequence = std.order.early (A: self.traverse A std.Function.id);
              forEach = std.order.early (
                A: ta: f:
                ta |> self.traverse A f
              );
            }
          );

        laws = std.doc "Traversable laws (conformance, identity law via `Identity` applicative)." (
          T:
          {
            values,
          }:
          let
            Identity = {
              pure = std.Function.id;
              map = f: x: f x;
              ap = x: f: f x;
            };
          in
          {
            conforms = T |> std.test.implements self;
            identity =
              values
              |> std.test.forAll "Traversable.identity" (
                ta: (ta |> T.traverse Identity Identity.pure) == Identity.pure ta
              );
          }
        );
      }
    );
}
