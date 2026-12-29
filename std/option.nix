{ std, ... }:
{
  std.Option =
    std.doc ''
      Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Monad`, `Alternative`, `Traversable`, `First`/`Last` Monoids).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        monad- = std.test.specOf std.Monad;
        alternative- = std.test.specOf std.Alternative;
        traversable- = std.test.specOf std.Traversable;

        target = self;
        values = [
          self.None
          (self.Some 1)
          (self.Some 2)
        ];
        x = 5;
        f = x: x + 1;
        g = x: x * 2;
        u = self.Some (x: x + 10);
        v = self.Some (x: x * 2);
        bindF = x: if x > 0 then self.Some (x + 1) else self.None;
        bindG = x: self.Some (x * 2);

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
          choice =
            (self.choice [
              self.None
              (self.Some 7)
              (self.Some 9)
            ])
            |> std.test.eq (self.Some 7);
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
          monad- = std.Monad;
          alternative- = std.Alternative;
          traversable- = std.Traversable;

        pure = self.Some;
        empty = self.None;

        alt =
          other: opt:
          opt
          |> self.match {
            Some = std.Function.const opt;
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

        or = std.doc "Returns the first `Some` (alias of `Option.alt`, symmetric with `and`/`xor` and `Result.or`)." self.alt;

        xor =
          other: opt:
          opt
          |> self.match {
            Some = std.Function.const (if other |> std.Value.lte self.Some then self.None else opt);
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
          std.doc "Left-biased `Option` Monoid (keeps the first `Some`)."
          <| std.object (
            { self, std, ... }:
            std.test.suite {
              monoid- = std.test.specOf std.Monoid;
              target = self;
              values = [
                std.Option.None
                (std.Option.Some 1)
                (std.Option.Some 2)
              ];
            }
            <| {
              monoid- = std.Monoid;
              empty = std.Option.None;
              append = std.Option.alt;
            }
          );

        Last =
          std.doc "Right-biased `Option` Monoid (keeps the last `Some`)."
          <| std.object (
            { self, std, ... }:
            std.test.suite {
              monoid- = std.test.specOf std.Monoid;
              target = self;
              values = [
                std.Option.None
                (std.Option.Some 1)
                (std.Option.Some 2)
              ];
            }
            <| {
              monoid- = std.Monoid;
              empty = std.Option.None;
              append =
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
