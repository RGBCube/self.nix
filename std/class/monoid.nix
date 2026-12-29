{ std, ... }:
{
  std.Monoid =
    std.doc ''
      Monoid class (`⊑ std.Semigroup`): `empty` + associative `append`, deriving `concat`, `when`, `times`, plus `Dual`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- =
          std.Semigroup
          |> std.Value.meet (
            std.Value.OpenStruct {
              empty = std.Any;
            }
          );

        Trait =
          std.doc "Self trait deriving `concat`, `when`, `times` from `self.empty` and `self.append`."
          <| std.object (
            { self, std, ... }:
            {
              semigroup- = std.Semigroup.Trait;

              concat = std.order.early (xs: xs |> std.List.fold self.empty (acc: x: acc |> self.append x));
              when = std.order.early (cond: x: if cond then x else self.empty);
              times = std.order.early (n: x: std.List.repeat n x |> self.concat);
            }
          );

        Dual = std.doc "Constructs the dual Monoid (`Dual M`) with flipped `append` order." (
          M:
          let
            append = b: a: b |> M.append a;
            concat = std.List.fold M.empty (acc: x: acc |> append x);
          in
          {
            inherit (M) empty;
            inherit append concat;
            when = cond: x: if cond then x else M.empty;
            times = n: x: std.List.repeat n x |> concat;
          }
        );

        laws =
          std.doc "Monoid laws (`Semigroup` laws + left identity, right identity, `concat` consistency)."
            (
              M: xs:
              std.Semigroup.laws M xs
              // {
                conforms = M |> std.test.implements self;
                leftIdentity = xs |> std.test.forAll "Monoid.leftIdentity" (x: (M.empty |> M.append x) == x);
                rightIdentity = xs |> std.test.forAll "Monoid.rightIdentity" (x: (x |> M.append M.empty) == x);
                concatConsistency =
                  (M.concat xs == (xs |> std.List.fold M.empty (acc: x: acc |> M.append x))) |> std.test.ok;
              }
            );
      }
    );
}
