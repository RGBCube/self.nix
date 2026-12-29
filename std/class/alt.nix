{ std, ... }:
{
  std.Alt =
    std.doc ''
      Associative choice on functors (`functor-`): `alt` (`fa |> alt fb`), deriving `choice1`.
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
            functor- = std.test.specOf std.Functor;

            cases.std.Alt = {
              conforms = A |> std.test.implements std.Alt;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Alt.associativity" (
                  a: b: c:
                  ((a |> A.alt b) |> A.alt c) == (a |> A.alt (b |> A.alt c))
                );
              distributivity =
                self.values
                |> std.test.forAllPairs "std.Alt.distributivity" (
                  a: b:
                  ((a |> A.alt b) |> A.map self.f) == ((a |> A.map self.f) |> A.alt (b |> A.map self.f))
                );
            };
          }
        )
      )
      <| {
        functor- = std.Functor;

        alt = std.Value.abstract std.Callable;

        choice1 =
          xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            let
              h = std.List.head' xs;
              t = std.List.tail' xs;
            in
            std.Option.Some (t |> std.List.fold h (acc: x: acc |> self.alt x));
      }
    );
}
