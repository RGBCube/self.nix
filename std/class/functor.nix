{ std, ... }:
{
  std.Functor =
    std.doc ''
      Covariant functor class (`fa |> map f`), deriving `as`, `void`, `flap`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- = std.Value.OpenStruct {
          map = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `as`, `void`, and `flap` from `self.map`."
          <| std.object (
            { self, std, ... }:
            {
              as = std.order.early (value: fa: fa |> self.map (std.Function.const value));
              void = std.order.early (fa: fa |> self.as std.Unit);
              flap = std.order.early (x: fa: fa |> self.map (f: f x));
            }
          );

        laws = std.doc "Functor laws (conformance, identity, composition)." (
          F:
          {
            values,
            f,
            g,
          }:
          {
            conforms = F |> std.test.implements self;
            identity = values |> std.test.forAll "Functor.identity" (v: (v |> F.map std.Function.id) == v);
            composition =
              values
              |> std.test.forAll "Functor.composition" (
                v: (v |> F.map (std.Function.compose f g)) == (v |> F.map g |> F.map f)
              );
          }
        );
      }
    );
}
