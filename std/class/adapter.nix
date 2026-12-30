{ std, ... }:
{
  std.Adapter =
    std.doc ''
      Profunctor / input-output adapter trait (`p |> adapt pre post`), deriving `mapInput` and `mapOutput`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            A = self.target;
            sameOn =
              inputs: p1: p2:
              inputs |> std.List.all (x: self.eval p1 x == self.eval p2 x);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            eval = p: x: p x;
            pre1 = std.Value.abstract std.Callable;
            pre2 = std.Value.abstract std.Callable;
            post1 = std.Value.abstract std.Callable;
            post2 = std.Value.abstract std.Callable;

            cases.std.Adapter = {
              conforms = A |> std.test.implements std.Adapter;
              identity =
                self.values
                |> std.test.forAll "std.Adapter.identity" (
                  p: sameOn self.inputs (p |> A.adapt std.Function.id std.Function.id) p
                );
              inputIdentity =
                self.values
                |> std.test.forAll "std.Adapter.inputIdentity" (
                  p: sameOn self.inputs (p |> A.mapInput std.Function.id) p
                );
              outputIdentity =
                self.values
                |> std.test.forAll "std.Adapter.outputIdentity" (
                  p: sameOn self.inputs (p |> A.mapOutput std.Function.id) p
                );
              adaptConsistency =
                self.values
                |> std.test.forAll "std.Adapter.adaptConsistency" (
                  p:
                  sameOn self.inputs (p |> A.adapt self.pre1 self.post1) (
                    p |> A.mapInput self.pre1 |> A.mapOutput self.post1
                  )
                );
              composition =
                self.values
                |> std.test.forAll "std.Adapter.composition" (
                  p:
                  sameOn self.inputs (
                    p |> A.adapt (std.Function.compose self.pre1 self.pre2) (std.Function.compose self.post1 self.post2)
                  ) (p |> A.adapt self.pre1 self.post2 |> A.adapt self.pre2 self.post1)
                );
            };
          }
        )
      )
      <| {
        adapt = std.Value.abstract std.Callable;
        mapInput = pre: self.adapt pre std.Function.id;
        mapOutput = post: self.adapt std.Function.id post;
      }
    );
}
