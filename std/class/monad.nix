{ std, ... }:
{
  std.Monad =
    std.doc ''
      Monad trait (`applicative-`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `ap`, `flatten`, `composeK`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.interfaceOf std.Applicative
        |> std.Value.meet (
          std.Value.OpenStruct {
            flatMap = std.Callable;
          }
        )
      )
      <| {
        applicative- = std.Applicative;

        flatMap =
          std.test.law "monad" (
            {
              values,
              x,
              bindF,
              bindG,
              ...
            }:
            {
              leftIdentity = ((self.pure x |> self.flatMap bindF) == bindF x) |> std.test.ok;
              rightIdentity =
                values |> std.test.forAll "Monad.rightIdentity" (m: (m |> self.flatMap self.pure) == m);
              associativity =
                values
                |> std.test.forAll "Monad.associativity" (
                  m: ((m |> self.flatMap bindF) |> self.flatMap bindG) == (m |> self.flatMap (v: bindF v |> self.flatMap bindG))
                );
            }
          )
          <| std.Callable;

        ap = ma: mf: mf |> self.flatMap (f: ma |> self.map f);
        flatten = mma: mma |> self.flatMap std.Function.id;
        composeK =
          g: f: x:
          f x |> self.flatMap g;
      }
    );
}
