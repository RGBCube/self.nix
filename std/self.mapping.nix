{ std }:
{
  Producer =
    std.document ''
      Covariant producer (`wrapped |> map fn`), deriving `as`, `void`.
    ''
    <| std.alias [ "Functor" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;
          fn1 = std.Contract.abstract std.Function;
          fn2 = std.Contract.abstract std.Function;

          cases.std.Producer = {
            implements = self.target |> std.test.implements std.Producer;
            identity =
              self.values
              |> std.test.forAll "std.Producer.identity" (
                value: value |> self.target.map std.Function.id |> std.cmp.eq value
              );
            composition =
              self.values
              |> std.test.forAll "std.Producer.composition" (
                value:
                value
                |> self.target.map (std.Function.compose self.fn1 self.fn2)
                |> std.cmp.eq (value |> self.target.map self.fn2 |> self.target.map self.fn1)
              );
          };
        })
      )
      <| {
        map = std.Contract.abstract std.Function;

        as = value: wrapped: wrapped |> self.map (std.Function.const value);
        void = wrapped: wrapped |> self.as std.Unit;
      }
    );

  Consumer =
    std.document ''
      Contravariant consumer (`consumer |> mapInput fn`): adapts inputs before feeding them into `consumer`.
    ''
    <| std.alias [ "Contravariant" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;
          inputs = std.Contract.abstract std.List;
          observe = std.Function.id;
          __sameOn =
            inputs: left: right:
            inputs |> std.List.all (input: self.observe left input == self.observe right input);
          fn1 = std.Contract.abstract std.Function;
          fn2 = std.Contract.abstract std.Function;

          cases.std.Consumer = {
            implements = self.target |> std.test.implements std.Consumer;
            identity =
              self.values
              |> std.test.forAll "std.Consumer.identity" (
                consumer: self.__sameOn self.inputs (consumer |> self.target.mapInput std.Function.id) consumer
              );
            composition =
              self.values
              |> std.test.forAll "std.Consumer.composition" (
                consumer:
                self.__sameOn self.inputs (
                  consumer |> self.target.mapInput (std.Function.compose self.fn1 self.fn2)
                ) (consumer |> self.target.mapInput self.fn1 |> self.target.mapInput self.fn2)
              );
          };
        })
      )
      <| {
        mapInput = std.Contract.abstract std.Function;
      }
    );

  Adapter =
    std.document ''
      Input-output adapter (`adapter |> adapt pre post`), deriving `mapInput` and `mapOutput`.
    ''
    <| std.alias [ "Profunctor" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;
          inputs = std.Contract.abstract std.List;
          observe = std.Function.id;
          __sameOn =
            inputs: left: right:
            inputs |> std.List.all (input: self.observe left input == self.observe right input);
          pre1 = std.Contract.abstract std.Function;
          pre2 = std.Contract.abstract std.Function;
          post1 = std.Contract.abstract std.Function;
          post2 = std.Contract.abstract std.Function;

          cases.std.Adapter = {
            implements = self.target |> std.test.implements std.Adapter;
            identity =
              self.values
              |> std.test.forAll "std.Adapter.identity" (
                adapter:
                self.__sameOn self.inputs (adapter |> self.target.adapt std.Function.id std.Function.id) adapter
              );
            inputIdentity =
              self.values
              |> std.test.forAll "std.Adapter.inputIdentity" (
                adapter: self.__sameOn self.inputs (adapter |> self.target.mapInput std.Function.id) adapter
              );
            outputIdentity =
              self.values
              |> std.test.forAll "std.Adapter.outputIdentity" (
                adapter: self.__sameOn self.inputs (adapter |> self.target.mapOutput std.Function.id) adapter
              );
            adaptConsistency =
              self.values
              |> std.test.forAll "std.Adapter.adaptConsistency" (
                adapter:
                self.__sameOn self.inputs (adapter |> self.target.adapt self.pre1 self.post1) (
                  adapter |> self.target.mapInput self.pre1 |> self.target.mapOutput self.post1
                )
              );
            composition =
              self.values
              |> std.test.forAll "std.Adapter.composition" (
                adapter:
                self.__sameOn self.inputs (
                  adapter
                  |> self.target.adapt (std.Function.compose self.pre1 self.pre2) (
                    std.Function.compose self.post1 self.post2
                  )
                ) (adapter |> self.target.adapt self.pre1 self.post2 |> self.target.adapt self.pre2 self.post1)
              );
          };
        })
      )
      <| {
        adapt = std.Contract.abstract std.Function;
        mapInput = pre: self.adapt pre std.Function.id;
        mapOutput = post: self.adapt std.Function.id post;
      }
    );

  Composable =
    std.document ''
      Composable morphism (`id`, `pipe`), deriving `compose` and `chain`.
    ''
    <| std.alias [ "Category" ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;
          same = left: right: left == right;

          cases.std.Composable = {
            implements = self.target |> std.test.implements std.Composable;
            leftIdentity =
              self.values
              |> std.test.forAll "std.Composable.leftIdentity" (
                morphism: self.same (self.target.id.pipe morphism) morphism
              );
            rightIdentity =
              self.values
              |> std.test.forAll "std.Composable.rightIdentity" (
                morphism: self.same (morphism.pipe self.target.id) morphism
              );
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
        })
      )
      <| {
        id = std.Contract.abstract std.Any;
        pipe = std.Contract.abstract std.Function;

        compose = prev: prev.pipe self;
        chain = list: list |> std.List.fold self.id (acc: next: acc.pipe next);
      }
    );
}
