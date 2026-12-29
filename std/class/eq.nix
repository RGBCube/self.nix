{ std, ... }:
{
  std.Eq =
    std.doc ''
      Equivalence relation class (`eq`, deriving `ne`).
    ''
    <| std.object (
      { self, std, ... }:
      {
        value- = std.Value.OpenStruct {
          eq = std.Callable;
        };

        Trait =
          std.doc "Self trait deriving `ne` from `self.eq`."
          <| std.object (
            { self, std, ... }:
            {
              ne = std.order.early (other: x: !(x |> self.eq other));
            }
          );

        laws =
          std.doc
            "Equivalence relation laws (conformance, reflexivity, symmetry, transitivity, `ne` negation)."
            (
              Eq: xs: {
                conforms = Eq |> std.test.implements self;
                reflexivity = xs |> std.test.forAll "Eq.reflexivity" (x: x |> Eq.eq x);
                symmetry = xs |> std.test.forAllPairs "Eq.symmetry" (a: b: (a |> Eq.eq b) == (b |> Eq.eq a));
                transitivity =
                  xs
                  |> std.test.forAllTriples "Eq.transitivity" (
                    a: b: c:
                    !((a |> Eq.eq b) && (b |> Eq.eq c)) || (a |> Eq.eq c)
                  );
                negation = xs |> std.test.forAllPairs "Eq.negation" (a: b: (a |> Eq.ne b) == !(a |> Eq.eq b));
              }
            );
      }
    );
}
