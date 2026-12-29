{ std, ... }:
{
  std.Monoid =
    std.doc ''
      Monoid trait (`semigroup-`): `empty` + associative `append`, deriving `concat`, `when`, `times`, and `Dual`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.interfaceOf std.Semigroup
        |> std.Value.meet (
          std.Value.OpenStruct {
            empty = std.Any;
          }
        )
      )
      <| {
        semigroup- = std.Semigroup;

        empty =
          std.test.law "monoid" (
            { values, ... }:
            {
              leftIdentity = values |> std.test.leftIdentity "Monoid.leftIdentity" self.empty self.append;
              rightIdentity = values |> std.test.rightIdentity "Monoid.rightIdentity" self.empty self.append;
            }
          )
          <| std.Value.abstract;

        concat =
          std.test.law "monoid" (
            { values, ... }:
            {
              concatConsistency =
                (self.concat values == (values |> std.List.fold self.empty (acc: x: acc |> self.append x)))
                |> std.test.ok;
            }
          )
          <| (xs: xs |> std.List.fold self.empty (acc: x: acc |> self.append x));

        when = cond: x: if cond then x else self.empty;
        times = n: x: std.List.repeat n x |> self.concat;

        Dual =
          std.doc "Dual Monoid of `self` with flipped `append` order."
          <| std.boundary (
            std.kernel.runtime.evalObject {
              inherit (std.reflect self) baseStd root;
              parent = std.Option.Some self;
              path = (std.reflect self).path ++ [ "Dual" ];
              defs =
                std.object (
                  { std, ... }:
                  {
                    monoid- = std.Monoid;
                    inherit (self) empty;
                    append = b: a: b |> self.append a;
                  }
                )
                |> std.kernel.def.flatten { };
            }
          );
      }
    );
}
