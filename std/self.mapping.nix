{ std, ... }:
{
  Producer =
    std.document ''
      Covariant producer trait (`fa |> map f`), deriving `as`, `void`, `feed`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            f = std.Value.abstract std.Function;
            g = std.Value.abstract std.Function;

            cases.std.Producer = {
              conforms = target |> std.test.implements std.Producer;
              identity =
                self.values
                |> std.test.forAll "std.Producer.identity" (
                  value: (value |> target.map std.Function.id) |> std.cmp.eq value
                );
              composition =
                self.values
                |> std.test.forAll "std.Producer.composition" (
                  value:
                  (value |> target.map (std.Function.compose self.f self.g))
                  |> std.cmp.eq (value |> target.map self.g |> target.map self.f)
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

  Consumer =
    std.document ''
      Contravariant consumer trait (`consumer |> mapInput f`): adapts inputs before feeding them into `consumer`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
            # Consumers are often functions; `observe` evaluates `consumer` on a sample input `x`.
            sameOn =
              inputs: left: right:
              inputs |> std.List.all (x: self.observe left x == self.observe right x);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            observe = consumer: x: consumer x;
            f = std.Value.abstract std.Function;
            g = std.Value.abstract std.Function;

            cases.std.Consumer = {
              conforms = target |> std.test.implements std.Consumer;
              identity =
                self.values
                |> std.test.forAll "std.Consumer.identity" (
                  consumer: sameOn self.inputs (consumer |> target.mapInput std.Function.id) consumer
                );
              composition =
                self.values
                |> std.test.forAll "std.Consumer.composition" (
                  consumer:
                  sameOn self.inputs (consumer |> target.mapInput (std.Function.compose self.f self.g)) (
                    consumer |> target.mapInput self.f |> target.mapInput self.g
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

  Adapter =
    std.document ''
      Profunctor / input-output adapter trait (`adapter |> adapt pre post`), deriving `mapInput` and `mapOutput`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
            sameOn =
              inputs: left: right:
              inputs |> std.List.all (x: self.observe left x == self.observe right x);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            observe = adapter: x: adapter x;
            pre1 = std.Value.abstract std.Function;
            pre2 = std.Value.abstract std.Function;
            post1 = std.Value.abstract std.Function;
            post2 = std.Value.abstract std.Function;

            cases.std.Adapter = {
              conforms = target |> std.test.implements std.Adapter;
              identity =
                self.values
                |> std.test.forAll "std.Adapter.identity" (
                  adapter: sameOn self.inputs (adapter |> target.adapt std.Function.id std.Function.id) adapter
                );
              inputIdentity =
                self.values
                |> std.test.forAll "std.Adapter.inputIdentity" (
                  adapter: sameOn self.inputs (adapter |> target.mapInput std.Function.id) adapter
                );
              outputIdentity =
                self.values
                |> std.test.forAll "std.Adapter.outputIdentity" (
                  adapter: sameOn self.inputs (adapter |> target.mapOutput std.Function.id) adapter
                );
              adaptConsistency =
                self.values
                |> std.test.forAll "std.Adapter.adaptConsistency" (
                  adapter:
                  sameOn self.inputs (adapter |> target.adapt self.pre1 self.post1) (
                    adapter |> target.mapInput self.pre1 |> target.mapOutput self.post1
                  )
                );
              composition =
                self.values
                |> std.test.forAll "std.Adapter.composition" (
                  adapter:
                  sameOn self.inputs (
                    adapter
                    |> target.adapt (std.Function.compose self.pre1 self.pre2) (
                      std.Function.compose self.post1 self.post2
                    )
                  ) (adapter |> target.adapt self.pre1 self.post2 |> target.adapt self.pre2 self.post1)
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

  Composable =
    std.document ''
      Category / composable morphism trait (`id`, `pipe`), deriving `compose` and `chain`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            same = a: b: a == b;

            cases.std.Composable = {
              conforms = target |> std.test.implements std.Composable;
              leftIdentity =
                self.values |> std.test.forAll "std.Composable.leftIdentity" (f: self.same (target.id.pipe f) f);
              rightIdentity =
                self.values |> std.test.forAll "std.Composable.rightIdentity" (f: self.same (f.pipe target.id) f);
              associativity =
                self.values
                |> std.test.forAllTriples "std.Composable.associativity" (
                  f: g: h:
                  self.same ((f.pipe g).pipe h) (f.pipe (g.pipe h))
                );
              composeDual =
                self.values
                |> std.test.forAllPairs "std.Composable.composeDual" (f: g: self.same (g.compose f) (f.pipe g));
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
