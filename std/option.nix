{ std, ... }:
{
  std.Option =
    std.doc ''
      Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Chainable`, `FallbackEmpty`, `Filterable`, `Traversable`, `First`/`Last` Reducibles).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        chainable- = std.test.specOf std.Chainable;
        fallbackEmpty- = std.test.specOf std.FallbackEmpty;
        filterable- = std.test.specOf std.Filterable;
        traversable- = std.test.specOf std.Traversable;

        target = self;
        values = [
          self.None
          (self.Some 1)
          (self.Some 2)
        ];
        x = 5;
        f = std.Int.add 1;
        g = std.Int.mul 2;
        pred = std.Int.gt 1;
        u = self.Some (std.Int.add 10);
        v = self.Some (std.Int.mul 2);
        bindF = x: (x |> std.Int.gt 0) |> std.Bool.thenSome (x |> std.Int.add 1);
        bindG = x: self.Some (x |> std.Int.mul 2);

        cases = {
          sequenceAllSome =
            (
              [
                (self.Some 1)
                (self.Some 2)
              ]
              |> std.List.sequence self
            )
            |> std.test.eq (
              self.Some [
                1
                2
              ]
            );
          sequenceWithNone =
            (
              [
                (self.Some 1)
                self.None
              ]
              |> std.List.sequence self
            )
            |> std.test.eq self.None;
          voidUsesUnit = (self.Some 1 |> self.void) |> std.test.eq (self.Some std.Unit);
          guardUsesUnit = (self.guard true) |> std.test.eq (self.Some std.Unit);
          xorBothSome = (self.Some 1 |> self.xor (self.Some 2)) |> std.test.eq self.None;
          xorOneSome = (self.Some 1 |> self.xor self.None) |> std.test.eq (self.Some 1);
          toResult = (self.None |> self.toResult "err") |> std.test.eq (std.Result.Err "err");
          fromResult = (std.Result.Ok 4 |> self.fromResult) |> std.test.eq (self.Some 4);
          orAlias = (self.None |> self.or (self.Some 5)) |> std.test.eq (self.Some 5);
          anyOf =
            (self.anyOf [
              self.None
              (self.Some 7)
              (self.Some 9)
            ])
            |> std.test.eq (self.Some 7);
          takeIfAndNot =
            (
              (5 |> self.takeIf (x: x > 0)) == self.Some 5
              && ((-1) |> self.takeIf (x: x > 0)) == self.None
              && (5 |> self.takeIfNot (x: x < 0)) == self.Some 5
              && ((-1) |> self.takeIfNot (x: x < 0)) == self.None
            )
            |> std.test.ok;
        };
      }
      <| (
        std.Value.Parameterized (O: O std.Any) (
          type:
          std.Function.fix (
            Option:
            std.Value.Variant { inherit (Option) Some None; }
            // {
              None = std.Value.Unit "std.Option.None";
              Some = std.Value.Data "std.Option.Some" type;
            }
          )
        )
        // {
          chainable- = std.Chainable;
          fallbackEmpty- = std.FallbackEmpty;
          filterable- = std.Filterable;
          traversable- = std.Traversable;

          pure = self.Some;
          empty = self.None;
          filterMap = self.flatMap;

          takeIf = std.doc "Returns `Some x` if `pred x` is true, else `None`." (
            pred: x: pred x |> std.Bool.thenSome x
          );

          takeIfNot = std.doc "Returns `Some x` if `pred x` is false, else `None`." (
            pred: x: pred x |> std.Bool.not |> std.Bool.thenSome x
          );

          or =
            other:
            self.match {
              Some = self.Some;
              None = std.Function.const other;
            };

          fold =
            init: f:
            self.match {
              Some = x: f init x;
              None = std.Function.const init;
            };

          traverse =
            A: f:
            self.match {
              Some = x: f x |> A.map self.Some;
              None = std.Function.const (A.pure self.None);
            };

          and =
            other:
            self.match {
              Some = std.Function.const other;
              None = std.Function.const self.None;
            };

          xor =
            other:
            self.match {
              Some =
                value:
                other
                |> self.match {
                  Some = std.Function.const self.None;
                  None = std.Function.const (self.Some value);
                };
              None = std.Function.const other;
            };

          toResult =
            std.doc "Converts `Option<T>` into `Result<T, E>` using `err` for `None` (dual of `Option.fromResult`)."
            <| (
              err:
              self.match {
                Some = std.Result.Ok;
                None = std.Function.const (std.Result.Err err);
              }
            );

          fromResult = std.doc "Converts `Result<T, E>` into `Option<T>`, discarding `Err` (dual of `Option.toResult`)." std.Result.toOption;

          First =
            std.doc "Left-biased `Option` Reducible (keeps the first `Some`)."
            <| std.object (
              { self, std, ... }:
              std.test.suite {
                reducible- = std.test.specOf std.Reducible;
                target = self;
                values = [
                  std.Option.None
                  (std.Option.Some 1)
                  (std.Option.Some 2)
                ];
              }
              <| {
                reducible- = std.Reducible;
                empty = std.Option.None;
                combine = std.Option.or;
              }
            );

          Last =
            std.doc "Right-biased `Option` Reducible (keeps the last `Some`)."
            <| std.object (
              { self, std, ... }:
              std.test.suite {
                reducible- = std.test.specOf std.Reducible;
                target = self;
                values = [
                  std.Option.None
                  (std.Option.Some 1)
                  (std.Option.Some 2)
                ];
              }
              <| {
                reducible- = std.Reducible;
                empty = std.Option.None;
                combine =
                  b: a:
                  b
                  |> std.Option.match {
                    Some = std.Function.const b;
                    None = std.Function.const a;
                  };
              }
            );
        }
      )
    );
}
