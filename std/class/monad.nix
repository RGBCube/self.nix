{ std, ... }:
{
  std.Monad =
    std.doc ''
      Monad trait (`applicative-`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `ap`, `flatten`, `composeK`, `pipeK`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            M = self.target;
          in
          {
            applicative- = std.test.specOf std.Applicative;
            bindF = std.Value.abstract std.Callable;
            bindG = std.Value.abstract std.Callable;

            cases.std.Monad = {
              conforms = M |> std.test.implements std.Monad;
              leftIdentity = ((M.pure self.x |> M.flatMap self.bindF) == self.bindF self.x) |> std.test.ok;
              rightIdentity =
                self.values |> std.test.forAll "std.Monad.rightIdentity" (m: (m |> M.flatMap M.pure) == m);
              associativity =
                self.values
                |> std.test.forAll "std.Monad.associativity" (
                  m:
                  ((m |> M.flatMap self.bindF) |> M.flatMap self.bindG)
                  == (m |> M.flatMap (v: self.bindF v |> M.flatMap self.bindG))
                );
              kleisliDual =
                ((M.composeK self.bindG self.bindF self.x) == (M.pipeK self.bindF self.bindG self.x))
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        applicative- = std.Applicative;

        flatMap = std.Value.abstract std.Callable;
        ap = ma: mf: mf |> self.flatMap (f: ma |> self.map f);
        flatten = mma: mma |> self.flatMap std.Function.id;
        composeK =
          g: f: x:
          f x |> self.flatMap g;
        pipeK =
          f: g: x:
          f x |> self.flatMap g;
      }
    );
}
