{ std, ... }:
{
  std.Semigroup =
    std.doc ''
      Associative binary operation trait (`a |> append b`), deriving `concat1` and `times1`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          append = std.Callable;
        }
      )
      <| {
        append =
          std.test.law "semigroup" (
            { values, ... }:
            {
              associativity = values |> std.test.associative "Semigroup.associativity" self.append;
            }
          )
          <| std.Callable;

        concat1 =
          xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            let
              h = builtins.head xs;
              t = std.List.generate (i: builtins.elemAt xs (i + 1)) (std.List.length xs - 1);
            in
            std.Option.Some (t |> std.List.fold h (acc: x: acc |> self.append x));

        times1 =
          n: x:
          if n <= 1 then x else std.List.repeat (n - 1) x |> std.List.fold x (acc: v: acc |> self.append v);
      }
    );
}
