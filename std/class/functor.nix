{ std, ... }:
{
  std.Functor =
    std.doc ''
      Covariant functor class (`fa |> map f`), deriving `as`, `void`, `flap`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        type- = std.Type.OpenStruct {
          map = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `as`, `void`, and `flap` from `self.map`."
          <| std.object (
            { self, std, ... }:
            {
              as = std.order.early (value: fa: fa |> self.map (std.trivial.const value));
              void = std.order.early (fa: fa |> self.as null);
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
            identity = values |> std.test.forAll "Functor.identity" (v: (v |> F.map std.trivial.id) == v);
            composition =
              values
              |> std.test.forAll "Functor.composition" (
                v: (v |> F.map (std.trivial.compose f g)) == (v |> F.map g |> F.map f)
              );
          }
        );
      }
    );
}
