{ std, ... }:
{
  std.Result =
    std.doc ''
      Fallible value (`std.Result.Ok` or `std.Result.Err`, callable as `std.Result OkT ErrT`, `Monad`, `Traversable`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        laws = {
          applicative = std.Applicative.laws self {
            values = [
              (self.Ok 3)
              (self.Err "e")
            ];
            f = x: x + 1;
            g = x: x * 2;
            x = 5;
            u = self.Ok (x: x + 10);
            v = self.Ok (x: x * 2);
          };
          monad = std.Monad.laws self {
            values = [
              (self.Ok 3)
              (self.Err "e")
            ];
            a = 4;
            f = x: if x > 0 then self.Ok (x + 1) else self.Err "neg";
            g = x: self.Ok (x * 2);
          };
          foldable = std.Foldable.laws self {
            values = [
              (self.Ok 3)
              (self.Err "e")
            ];
            f = x: x + 1;
          };
          traversable = std.Traversable.laws self {
            values = [
              (self.Ok 3)
              (self.Err "e")
            ];
          };
        };
        collectOk =
          (
            [
              (self.Ok 1)
              (self.Ok 2)
            ]
            |> self.collect
          )
          |> std.test.eq (
            self.Ok [
              1
              2
            ]
          );
        collectErr =
          (
            [
              (self.Ok 1)
              (self.Err "bad")
            ]
            |> self.collect
          )
          |> std.test.eq (self.Err "bad");
        unwrapOkOrErr =
          ((self.Ok 5 |> self.unwrapOkOrErr) + (self.Err 3 |> self.unwrapOkOrErr)) |> std.test.eq 8;
        swap = (self.Ok 1 |> self.swap) |> std.test.eq (self.Err 1);
        toListErr = (self.Err "e" |> self.toListErr) |> std.test.eq [ "e" ];
        flattenErr = (self.Err (self.Ok 9) |> self.flattenErr) |> std.test.eq (self.Ok 9);
      }
      <| {
        monad- = std.Monad.Trait;
        traversable-- = std.Traversable.Trait;

        pure = self.Ok;

        fold =
          init: f:
          self.match {
            Ok = x: f init x;
            Err = std.trivial.const init;
          };

        traverse =
          A: f:
          self.match {
            Ok = x: f x |> A.map self.Ok;
            Err = e: A.pure (self.Err e);
          };

        collect = std.List.sequence self;

        anyErr =
          pred:
          self.match {
            Ok = std.trivial.const false;
            Err = pred;
          };

        allErr =
          pred:
          self.match {
            Ok = std.trivial.const true;
            Err = pred;
          };

        toOptionErr = self.match {
          Ok = std.trivial.const std.Option.None;
          Err = std.Option.Some;
        };

        expectErr' =
          msg:
          self.match {
            Ok = std.trivial.const (throw msg);
            Err = std.trivial.id;
          };

        unwrapErrOr =
          default:
          self.match {
            Ok = std.trivial.const default;
            Err = std.trivial.id;
          };

        unwrapOkOrErr = self.match {
          Ok = std.trivial.id;
          Err = std.trivial.id;
        };

        mapErrOr =
          default: f:
          self.match {
            Ok = std.trivial.const default;
            Err = f;
          };

        flatMapErr =
          f:
          self.match {
            inherit (self) Ok;
            Err = f;
          };

        flattenErr = self.flatMapErr (std.Type.check' self);

        and =
          other:
          self.match {
            Ok = std.trivial.const other;
            inherit (self) Err;
          };

        or =
          other: res:
          res
          |> self.match {
            Ok = std.trivial.const res;
            Err = std.trivial.const other;
          };

        swap = self.match {
          Ok = self.Err;
          Err = self.Ok;
        };

        toListErr = self.match {
          Ok = std.trivial.const std.List.empty;
          Err = std.List.once;
        };
      }
    );
}
