{ std, ... }:
{
  std.FallbackEmpty =
    std.doc ''
      Fallback with an empty identity (`applicable-`, `fallback-`): `empty` + `or` (`fa |> or fb`), deriving `guard` and `anyOf`.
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
            applicable- = std.test.specOf std.Applicable;
            fallback- = std.test.specOf std.Fallback;

            cases.std.FallbackEmpty = {
              conforms = A |> std.test.implements std.FallbackEmpty;
              leftIdentity =
                self.values |> std.test.forAll "std.FallbackEmpty.leftIdentity" (x: (A.empty |> A.or x) == x);
              rightIdentity =
                self.values |> std.test.forAll "std.FallbackEmpty.rightIdentity" (x: (x |> A.or A.empty) == x);
              leftZero =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftZero" (w: (A.empty |> A.apply w) == A.empty);
              leftDistributivity =
                self.values
                |> std.test.forAll "std.FallbackEmpty.leftDistributivity" (
                  w: ((self.u |> A.or self.v) |> A.apply w) == ((self.u |> A.apply w) |> A.or (self.v |> A.apply w))
                );
            };
          }
        )
      )
      <| {
        applicable- = std.Applicable;
        fallback- = std.Fallback;

        empty = std.Value.abstract std.Any;

        guard = cond: if cond then self.pure std.Unit else self.empty;
        anyOf = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.or x);
      }
    );
}
