{ std, ... }:
{
  std.Alternative =
    std.doc ''
      Monoid on applicative functors (`applicative-`): `empty` + `alt` (`fa |> alt fb`), deriving `guard` and `choice`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.interfaceOf std.Applicative
        |> std.Value.meet (
          std.Value.OpenStruct {
            empty = std.Any;
            alt = std.Callable;
          }
        )
      )
      <| {
        applicative- = std.Applicative;

        empty =
          std.test.law "alternative" (
            { values, ... }:
            {
              leftIdentity = values |> std.test.leftIdentity "Alternative.leftIdentity" self.empty self.alt;
              rightIdentity = values |> std.test.rightIdentity "Alternative.rightIdentity" self.empty self.alt;
            }
          )
          <| std.Value.abstract;

        alt =
          std.test.law "alternative" (
            { values, ... }:
            {
              associativity = values |> std.test.associative "Alternative.associativity" self.alt;
            }
          )
          <| std.Callable;

        guard = cond: if cond then self.pure std.Unit else self.empty;
        choice = xs: xs |> std.List.fold self.empty (acc: x: acc |> self.alt x);
      }
    );
}
