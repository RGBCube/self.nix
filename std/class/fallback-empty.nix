{ std, ... }:
{
  std.FallbackEmpty =
    std.doc ''
      Left-biased fallback with an empty identity (`fallback-`): `empty` + `or` (`fa |> or fb`), deriving `guard` and `anyOf`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            A = self.target;
          in
          {
            fallback- = std.test.specOf std.Fallback;

            cases.std.FallbackEmpty = {
              conforms = A |> std.test.implements std.FallbackEmpty;
              leftIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftIdentity" (x: (A.empty |> A.or x) |> std.cmp.eq x);
              rightIdentity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.rightIdentity" (x: (x |> A.or A.empty) |> std.cmp.eq x);
              leftZero =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftZero" (w: (A.empty |> A.apply w) |> std.cmp.eq A.empty);
              leftDistributivity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                  w:
                  ((self.u |> A.or self.v) |> A.apply w)
                  |> std.cmp.eq ((self.u |> A.apply w) |> A.or (self.v |> A.apply w))
                );
            };
          }
        )
      )
      <| {
        fallback- = std.Fallback;

        empty = std.Value.abstract std.Any;

        guard = cond: cond |> std.Bool.branch (self.pure std.Unit) self.empty;
        anyOf = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.or x);
      }
    );
}
