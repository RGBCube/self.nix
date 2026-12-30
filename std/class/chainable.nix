{ std, ... }:
{
  std.Chainable =
    std.doc ''
      Sequential chaining trait (`applicable-`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `apply`, `flatten`, `composeChain`, `pipeChain`.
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
            applicable- = std.test.specOf std.Applicable;
            bindF = std.Value.abstract std.Callable;
            bindG = std.Value.abstract std.Callable;

            cases.std.Chainable = {
              conforms = M |> std.test.implements std.Chainable;
              leftIdentity =
                ((M.pure self.x |> M.flatMap self.bindF) |> std.cmp.eq (self.bindF self.x)) |> std.test.ok;
              rightIdentity =
                self.values
                |> std.test.forAll "std.Chainable.rightIdentity" (m: (m |> M.flatMap M.pure) |> std.cmp.eq m);
              associativity =
                self.values
                |> std.test.forAll "std.Chainable.associativity" (
                  m:
                  ((m |> M.flatMap self.bindF) |> M.flatMap self.bindG)
                  |> std.cmp.eq (m |> M.flatMap (v: self.bindF v |> M.flatMap self.bindG))
                );
              chainDual =
                (
                  (M.composeChain self.bindG self.bindF self.x)
                  |> std.cmp.eq (M.pipeChain self.bindF self.bindG self.x)
                )
                |> std.test.ok;
            };
          }
        )
      )
      <| {
        applicable- = std.Applicable;

        flatMap = std.Value.abstract std.Callable;
        apply = ma: mf: mf |> self.flatMap (f: ma |> self.map f);
        flatten = mma: mma |> self.flatMap std.Function.id;
        composeChain =
          g: f: x:
          f x |> self.flatMap g;
        pipeChain =
          f: g: x:
          f x |> self.flatMap g;
      }
    );
}
