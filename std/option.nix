{ std, ... }:
{
  std.Option =
    std.doc ''
      Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Monad`, `Alternative`, `Traversable`, `First`/`Last` Monoids).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = {
          applicative = std.Applicative.laws self {
            values = [
              self.None
              (self.Some 3)
            ];
            f = x: x + 1;
            g = x: x * 2;
            x = 5;
            u = self.Some (x: x + 10);
            v = self.Some (x: x * 2);
          };
          monad = std.Monad.laws self {
            values = [
              self.None
              (self.Some 3)
            ];
            a = 4;
            f = x: if x > 0 then self.Some (x + 1) else self.None;
            g = x: self.Some (x * 2);
          };
          alternative = std.Alternative.laws self [
            self.None
            (self.Some 1)
            (self.Some 2)
          ];
          foldable = std.Foldable.laws self {
            values = [
              self.None
              (self.Some 3)
            ];
            f = x: x + 1;
          };
          traversable = std.Traversable.laws self {
            values = [
              self.None
              (self.Some 3)
            ];
          };
          firstMonoid = std.Monoid.laws self.First [
            self.None
            (self.Some 1)
            (self.Some 2)
          ];
          lastMonoid = std.Monoid.laws self.Last [
            self.None
            (self.Some 1)
            (self.Some 2)
          ];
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
        choice =
          (self.choice [
            self.None
            (self.Some 7)
            (self.Some 9)
          ])
          |> std.test.eq (self.Some 7);
      }
      <| {
        monad- = std.Monad.Trait;
        alternative-- = std.Alternative.Trait;
        traversable--- = std.Traversable.Trait;

        pure = self.Some;
        empty = self.None;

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
          other: opt:
          opt
          |> self.match {
            Some = std.Function.const (if other |> std.Value.lte self.Some then self.None else opt);
            None = std.Function.const other;
          };

        toNullable = self.match {
          Some = std.Function.id;
          None = std.Function.const null;
        };

        okOr =
          err:
          self.match {
            Some = std.Result.Ok;
            None = std.Function.const (std.Result.Err err);
          };

        First =
          std.doc "Left-biased `Option` Monoid (keeps the first `Some`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
              empty = self.None;
              append = self.alt;
            }
          );

        Last =
          std.doc "Right-biased `Option` Monoid (keeps the last `Some`)."
          <| std.object (
            { std, ... }:
            {
              monoid- = std.Monoid.Trait;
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
    );
}
