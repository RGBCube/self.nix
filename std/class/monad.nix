{ std, ... }:
{
  std.Monad =
    std.doc ''
      Monad class (`⊑ std.Applicative`): `pure` + `flatMap` (`ma |> flatMap f`), deriving `ap`, `flatten`, `andThen`, `composeK`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        type- =
          std.Applicative
          |> std.Type.unify (
            std.Type.OpenStruct {
              flatMap = std.Callable;
            }
          );

        Trait =
          std.doc "Self trait deriving `ap`, `flatten`, `andThen`, and Kleisli `composeK` from `self.pure` and `self.flatMap`."
          <| std.object (
            { self, std, ... }:
            {
              applicative- = std.Applicative.Trait;

              ap = std.order.early (ma: mf: mf |> self.flatMap (f: ma |> self.map f));
              flatten = std.order.early (mma: mma |> self.flatMap std.trivial.id);
              andThen = std.order.early (mb: ma: ma |> self.flatMap (std.trivial.const mb));
              composeK = std.order.early (
                g: f: x:
                f x |> self.flatMap g
              );
            }
          );

        laws = std.doc "Monad laws (conformance, left identity, right identity, associativity)." (
          M:
          {
            values,
            a,
            f,
            g,
          }:
          {
            conforms = M |> std.test.implements self;
            leftIdentity = ((M.pure a |> M.flatMap f) == f a) |> std.test.ok;
            rightIdentity = values |> std.test.forAll "Monad.rightIdentity" (m: (m |> M.flatMap M.pure) == m);
            associativity =
              values
              |> std.test.forAll "Monad.associativity" (
                m: ((m |> M.flatMap f) |> M.flatMap g) == (m |> M.flatMap (x: f x |> M.flatMap g))
              );
          }
        );
      }
    );
}
