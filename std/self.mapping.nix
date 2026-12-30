{ std, ... }:
{
  Producer =
    std.document ''
      Covariant producer trait (`wrapped |> map fn`), deriving `as`, `void`, `feed`.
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
            fn1 = std.Value.abstract std.Function;
            fn2 = std.Value.abstract std.Function;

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
                  (value |> target.map (std.Function.compose self.fn1 self.fn2))
                  |> std.cmp.eq (value |> target.map self.fn2 |> target.map self.fn1)
                );
            };
          }
        )
      )
      <| {
        map = std.Value.abstract std.Function;

        as = value: wrapped: wrapped |> self.map (std.Function.const value);
        void = wrapped: wrapped |> self.as std.Unit;
        feed = value: wrapped: wrapped |> self.map (fn: fn value);
      }
    );

  Consumer =
    std.document ''
      Contravariant consumer trait (`consumer |> mapInput fn`): adapts inputs before feeding them into `consumer`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
            # Consumers are often functions; `observe` evaluates `consumer` on a sample input.
            sameOn =
              inputs: left: right:
              inputs |> std.List.all (input: self.observe left input == self.observe right input);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            observe = consumer: input: consumer input;
            fn1 = std.Value.abstract std.Function;
            fn2 = std.Value.abstract std.Function;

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
                  sameOn self.inputs (consumer |> target.mapInput (std.Function.compose self.fn1 self.fn2)) (
                    consumer |> target.mapInput self.fn1 |> target.mapInput self.fn2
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
              inputs |> std.List.all (input: self.observe left input == self.observe right input);
          in
          {
            spec- = std.test.Spec;
            inputs = std.Value.abstract std.List;
            observe = adapter: input: adapter input;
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
            same = left: right: left == right;

            cases.std.Composable = {
              conforms = target |> std.test.implements std.Composable;
              leftIdentity =
                self.values
                |> std.test.forAll "std.Composable.leftIdentity" (morphism: self.same (target.id.pipe morphism) morphism);
              rightIdentity =
                self.values
                |> std.test.forAll "std.Composable.rightIdentity" (morphism: self.same (morphism.pipe target.id) morphism);
              associativity =
                self.values
                |> std.test.forAllTriples "std.Composable.associativity" (
                  first: second: third:
                  self.same ((first.pipe second).pipe third) (first.pipe (second.pipe third))
                );
              composeDual =
                self.values
                |> std.test.forAllPairs "std.Composable.composeDual" (
                  first: second: self.same (second.compose first) (first.pipe second)
                );
            };
          }
        )
      )
      <| {
        id = std.Value.abstract std.Any;
        pipe = std.Value.abstract std.Function;

        compose = prev: prev.pipe self;
        chain = list: list |> std.List.fold self.id (acc: next: acc.pipe next);
      }
    );
}
