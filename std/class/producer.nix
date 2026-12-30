{ std, ... }:
{
  std.Producer =
    std.doc ''
      Covariant producer trait (`fa |> map f`), deriving `as`, `void`, `feed`.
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

            cases.std.Producer = {
              conforms = self.target |> std.test.implements std.Producer;
              identity =
                self.values
                |> std.test.forAll "std.Producer.identity" (
                  v: (v |> self.target.map std.Function.id) |> std.cmp.eq v
                );
              composition =
                self.values
                |> std.test.forAll "std.Producer.composition" (
                  v:
                  (v |> self.target.map (std.Function.compose self.f self.g))
                  |> std.cmp.eq (v |> self.target.map self.g |> self.target.map self.f)
                );
            };
          }
        )
      )
      <| {
        map = std.Value.abstract std.Callable;

        as = value: fa: fa |> self.map (std.Function.const value);
        void = fa: fa |> self.as std.Unit;
        feed = x: fa: fa |> self.map (f: f x);
      }
    );
}
