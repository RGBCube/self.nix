{ std, ... }:
{
  std.Consumer =
    std.doc ''
      Contravariant consumer trait (`c |> mapInput f`): adapts inputs before feeding them into `c`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            C = self.target;
            # Consumers are often functions; `eval` observes `c` on a sample input `x`.
            sameOn =
              inputs: c1: c2:
              inputs |> std.List.all (x: self.eval c1 x == self.eval c2 x);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            eval = c: x: c x;
            f = std.Value.abstract std.Callable;
            g = std.Value.abstract std.Callable;

            cases.std.Consumer = {
              conforms = C |> std.test.implements std.Consumer;
              identity =
                self.values
                |> std.test.forAll "std.Consumer.identity" (
                  c: sameOn self.inputs (c |> C.mapInput std.Function.id) c
                );
              composition =
                self.values
                |> std.test.forAll "std.Consumer.composition" (
                  c:
                  sameOn self.inputs (c |> C.mapInput (std.Function.compose self.f self.g)) (
                    c |> C.mapInput self.f |> C.mapInput self.g
                  )
                );
            };
          }
        )
      )
      <| {
        mapInput = std.Value.abstract std.Callable;
      }
    );
}
