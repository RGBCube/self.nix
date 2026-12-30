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
            f = std.Value.abstract std.Function;
            g = std.Value.abstract std.Function;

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
        map = std.Value.abstract std.Function;

        as = value: fa: fa |> self.map (std.Function.const value);
        void = fa: fa |> self.as std.Unit;
        feed = x: fa: fa |> self.map (f: f x);
      }
    );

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
            f = std.Value.abstract std.Function;
            g = std.Value.abstract std.Function;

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
        mapInput = std.Value.abstract std.Function;
      }
    );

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
            pre1 = std.Value.abstract std.Function;
            pre2 = std.Value.abstract std.Function;
            post1 = std.Value.abstract std.Function;
            post2 = std.Value.abstract std.Function;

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
        adapt = std.Value.abstract std.Function;
        mapInput = pre: self.adapt pre std.Function.id;
        mapOutput = post: self.adapt std.Function.id post;
      }
    );

  std.Composable =
    std.doc ''
      Category / composable morphism trait (`id`, `pipe`), deriving `compose` and `chain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            C = self.target;
          in
          {
            spec- = std.test.Spec;
            same = a: b: a == b;

            cases.std.Composable = {
              conforms = C |> std.test.implements std.Composable;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Composable.leftIdentity" (f: self.same (C.id.pipe f) f);
              rightIdentity =
                self.values
                |> std.test.forAll "std.Composable.rightIdentity" (f: self.same (f.pipe C.id) f);
              associativity =
                self.values
                |> std.test.forAllTriples "std.Composable.associativity" (
                  f: g: h:
                  self.same ((f.pipe g).pipe h) (f.pipe (g.pipe h))
                );
              composeDual =
                self.values
                |> std.test.forAllPairs "std.Composable.composeDual" (
                  f: g: self.same (g.compose f) (f.pipe g)
                );
            };
          }
        )
      )
      <| {
        id = std.Value.abstract std.Any;
        pipe = std.Value.abstract std.Function;

        compose = prev: prev.pipe self;
        chain = xs: xs |> std.List.fold self.id (acc: next: acc.pipe next);
      }
    );
}
