{ std, ... }:
{
  std.Option =
    std.doc ''
      Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Monad`, `Alternative`, `Traversable`, `First`/`Last` Monoids).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws =
          let
            fixture = {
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
            };
          in
          {
            monad = std.test.laws std.Monad self fixture;
            alternative = std.test.laws std.Alternative self fixture;
            traversable = std.test.laws std.Traversable self fixture;
            firstMonoid = std.test.laws std.Monoid self.First fixture;
            lastMonoid = std.test.laws std.Monoid self.Last fixture;
          };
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
        okOr = (self.None |> self.okOr "err") |> std.test.eq (std.Result.Err "err");
        fromResult = (std.Result.Ok 4 |> self.fromResult) |> std.test.eq (self.Some 4);
        orAlias = (self.None |> self.or (self.Some 5)) |> std.test.eq (self.Some 5);
        choice =
          (self.choice [
            self.None
            (self.Some 7)
            (self.Some 9)
          ])
          |> std.test.eq (self.Some 7);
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

        okOr =
          err:
          self.match {
            Some = std.Result.Ok;
            None = std.Function.const (std.Result.Err err);
          };

        fromResult = std.doc "Converts `Result<T, E>` into `Option<T>`, discarding `Err` (dual of `Option.okOr`)." std.Result.toOption;

        First =
          std.doc "Left-biased `Option` Monoid (keeps the first `Some`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.None;
              append = self.alt;
            }
          );

        Last =
          std.doc "Right-biased `Option` Monoid (keeps the last `Some`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid;
              empty = self.None;
              append =
                b: a:
                b
                |> self.match {
                  Some = std.Function.const b;
                  None = std.Function.const a;
                };
            }
          );
      }
      )
    );
}
