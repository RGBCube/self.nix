{ std, ... }:
{
  std.Alternative =
    std.doc ''
      Monoid on applicative functors (`⊑ std.Applicative`): `empty` + `alt` (`fa |> alt fb`), deriving `guard` and `choice`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- =
          std.Applicative
          |> std.Value.meet (
            std.Value.OpenStruct {
              empty = std.Any;
              alt = std.Callable;
            }
          );

        Trait =
          std.doc "Self trait deriving `guard` and `choice` from `self.empty`, `self.alt`, and `self.pure`."
          <| std.object (
            { self, std, ... }:
            {
              applicative- = std.Applicative.Trait;

              guard = std.order.early (cond: if cond then self.pure std.Unit else self.empty);
              choice = std.order.early (xs: xs |> std.List.fold self.empty (acc: x: acc |> self.alt x));
            }
          );

        laws = std.doc "Alternative monoid laws (conformance, left/right identity, associativity)." (
          Alt: xs: {
            conforms = Alt |> std.test.implements self;
            leftIdentity = xs |> std.test.forAll "Alternative.leftIdentity" (x: (Alt.empty |> Alt.alt x) == x);
            rightIdentity =
              xs |> std.test.forAll "Alternative.rightIdentity" (x: (x |> Alt.alt Alt.empty) == x);
            associativity =
              xs
              |> std.test.forAllTriples "Alternative.associativity" (
                a: b: c:
                ((a |> Alt.alt b) |> Alt.alt c) == (a |> Alt.alt (b |> Alt.alt c))
              );
          }
        );
      }
    );
}
