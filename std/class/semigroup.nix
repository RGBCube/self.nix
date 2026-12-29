{ std, ... }:
{
  std.Semigroup =
    std.doc ''
      Associative binary operation class (`a |> append b`), deriving `appendAll1` and `times1`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        type- = std.Type.OpenStruct {
          append = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `appendAll1` and `times1` from `self.append`."
          <| std.object (
            { self, std, ... }:
            {
              appendAll1 = std.order.early (
                xs:
                if std.List.isEmpty xs then
                  std.Option.None
                else
                  let
                    h = builtins.head xs;
                    t = std.List.generate (i: builtins.elemAt xs (i + 1)) (std.List.length xs - 1);
                  in
                  std.Option.Some (t |> std.List.fold h (acc: x: acc |> self.append x))
              );

              times1 = std.order.early (
                n: x:
                if n <= 1 then x else std.List.repeat (n - 1) x |> std.List.fold x (acc: v: acc |> self.append v)
              );
            }
          );

        laws = std.doc "Semigroup laws (conformance, associativity)." (
          S: xs: {
            conforms = S |> std.test.implements self;
            associativity =
              xs
              |> std.test.forAllTriples "Semigroup.associativity" (
                a: b: c:
                ((a |> S.append b) |> S.append c) == (a |> S.append (b |> S.append c))
              );
          }
        );
      }
    );
}
