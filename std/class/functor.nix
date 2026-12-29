{ std, ... }:
{
  std.Functor =
    std.doc ''
      Covariant functor trait (`fa |> map f`), deriving `as`, `void`, `flap`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;
            f = std.Value.abstract std.Callable;
            g = std.Value.abstract std.Callable;

            cases.std.Functor = {
              conforms = self.target |> std.test.implements std.Functor;
              identity =
                self.values
                |> std.test.forAll "std.Functor.identity" (v: (v |> self.target.map std.Function.id) == v);
              composition =
                self.values
                |> std.test.forAll "std.Functor.composition" (
                  v:
                  (v |> self.target.map (std.Function.compose self.f self.g))
                  == (v |> self.target.map self.g |> self.target.map self.f)
                );
            };
          }
        )
      )
      <| {
        map = std.Value.abstract std.Callable;

        as = value: fa: fa |> self.map (std.Function.const value);
        void = fa: fa |> self.as std.Unit;
        flap = x: fa: fa |> self.map (f: f x);
      }
    );
}
