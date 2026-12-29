{ std, ... }:
{
  std.Semigroup =
    std.doc ''
      Associative binary operation trait (`a |> append b`), deriving `concat1` and `times1`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Semigroup = {
              conforms = self.target |> std.test.implements std.Semigroup;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Semigroup.associativity" (
                  a: b: c:
                  ((a |> self.target.append b) |> self.target.append c)
                  == (a |> self.target.append (b |> self.target.append c))
                );
            };
          }
        )
      )
      <| {
        append = std.Value.abstract std.Callable;

        concat1 =
          xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            let
              h = std.List.head' xs;
              t = std.List.tail' xs;
            in
            std.Option.Some (t |> std.List.fold h (acc: x: acc |> self.append x));

        times1 =
          n: x:
          if n <= 1 then x else std.List.repeat (n - 1) x |> std.List.fold x (acc: v: acc |> self.append v);
      }
    );
}
