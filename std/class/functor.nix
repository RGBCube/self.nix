{ std, ... }:
{
  std.Functor =
    std.doc ''
      Covariant functor trait (`fa |> map f`), deriving `as`, `void`, `flap`.
    ''
    <| std.object (
      { self, std, ... }:
      std.Value.interface (
        std.Value.OpenStruct {
          map = std.Callable;
        }
      )
      <| {
        map =
          std.test.law "functor" (
            {
              values,
              f,
              g,
              ...
            }:
            {
              identity = values |> std.test.forAll "Functor.identity" (v: (v |> self.map std.Function.id) == v);
              composition =
                values
                |> std.test.forAll "Functor.composition" (
                  v: (v |> self.map (std.Function.compose f g)) == (v |> self.map g |> self.map f)
                );
            }
          )
          <| std.Callable;

        as = value: fa: fa |> self.map (std.Function.const value);
        void = fa: fa |> self.as std.Unit;
        flap = x: fa: fa |> self.map (f: f x);
      }
    );
}
