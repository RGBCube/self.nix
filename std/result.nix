{ std, ... }:
{
  std.Result =
    std.doc ''
      Fallible value (`std.Result.Ok` or `std.Result.Err`, callable as `std.Result OkT ErrT`, `Monad`, `Traversable`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        monad- = std.test.specOf std.Monad;
        alt- = std.test.specOf std.Alt;
        bifunctor- = std.test.specOf std.Bifunctor;
        traversable- = std.test.specOf std.Traversable;

        target = self;
        values = [
          (self.Ok 3)
          (self.Err "e")
        ];
        x = 5;
        f = x: x + 1;
        g = x: x * 2;
        secondF = s: "${s}!";
        secondG = s: "${s}?";
        u = self.Ok (x: x + 10);
        v = self.Ok (x: x * 2);
        bindF = x: if x > 0 then self.Ok (x + 1) else self.Err "neg";
        bindG = x: self.Ok (x * 2);

        cases = {
          sequenceOk =
            (
              [
                (self.Ok 1)
                (self.Ok 2)
              ]
              |> std.List.sequence self
            )
            |> std.test.eq (
              self.Ok [
                1
                2
              ]
            );
          sequenceErr =
            (
              [
                (self.Ok 1)
                (self.Err "bad")
              ]
              |> std.List.sequence self
            )
            |> std.test.eq (self.Err "bad");
          unwrapOkOrErr =
            ((self.Ok 5 |> self.unwrapOkOrErr) + (self.Err 3 |> self.unwrapOkOrErr)) |> std.test.eq 8;
          swap = (self.Ok 1 |> self.swap) |> std.test.eq (self.Err 1);
          fromOptionSome = (std.Option.Some 7 |> self.fromOption "missing") |> std.test.eq (self.Ok 7);
          fromOptionNone = (std.Option.None |> self.fromOption "missing") |> std.test.eq (self.Err "missing");
          toListErr = (self.Err "e" |> self.toListErr) |> std.test.eq [ "e" ];
          flattenErr = (self.Err (self.Ok 9) |> self.flattenErr) |> std.test.eq (self.Ok 9);
        };
      }
      <| (
        std.Value.Parameterized (R: R std.Any std.Any) (
          ok: err:
          std.Function.fix (
            Result:
            std.Value.Variant { inherit (Result) Ok Err; }
            // {
              Ok = std.Value.Data "std.Result.Ok" ok;
              Err = std.Value.Data "std.Result.Err" err;
            }
          )
        )
        // {
          monad- = std.Monad;
          alt- = std.Alt;
          bifunctor- = std.Bifunctor;
          traversable- = std.Traversable;

          pure = self.Ok;

          bimap =
            f: g:
            self.match {
              Ok = value: self.Ok (f value);
              Err = error: self.Err (g error);
            };

          map = self.first;
          mapErr = self.second;

          flatMap =
            f:
            self.match {
              Ok = f;
              inherit (self) Err;
            };

        toOption = self.match {
          Ok = std.Option.Some;
          Err = std.Function.const std.Option.None;
        };

        fromOption = std.doc "Converts `Option<T>` into `Result<T, E>` using `err` for `None` (dual of `Result.toOption`)." std.Option.toResult;

        unwrap' = self.match {
          Ok = std.Function.id;
          Err = error: throw "Result.unwrap': ${toString error}";
        };

        expect' =
          msg:
          self.match {
            Ok = std.Function.id;
            Err = error: throw "${msg}: ${toString error}";
          };

        unwrapErr' = self.match {
          Ok = std.Function.const (throw "Result.unwrapErr': called on Ok");
          Err = std.Function.id;
        };

        unwrapOr =
          default:
          self.match {
            Ok = std.Function.id;
            Err = std.Function.const default;
          };

        mapOr =
          default: f:
          self.match {
            Ok = f;
            Err = std.Function.const default;
          };

        fold =
          init: f:
          self.match {
            Ok = x: f init x;
            Err = std.Function.const init;
          };

        traverse =
          A: f:
          self.match {
            Ok = x: f x |> A.map self.Ok;
            Err = e: A.pure (self.Err e);
          };

        anyErr =
          pred:
          self.match {
            Ok = std.Function.const false;
            Err = pred;
          };

        allErr =
          pred:
          self.match {
            Ok = std.Function.const true;
            Err = pred;
          };

        toOptionErr = self.match {
          Ok = std.Function.const std.Option.None;
          Err = std.Option.Some;
        };

        expectErr' =
          msg:
          self.match {
            Ok = std.Function.const (throw msg);
            Err = std.Function.id;
          };

        unwrapErrOr =
          default:
          self.match {
            Ok = std.Function.const default;
            Err = std.Function.id;
          };

        unwrapOkOrErr = self.match {
          Ok = std.Function.id;
          Err = std.Function.id;
        };

        mapErrOr =
          default: f:
          self.match {
            Ok = std.Function.const default;
            Err = f;
          };

        flatMapErr =
          f:
          self.match {
            inherit (self) Ok;
            Err = f;
          };

        flattenErr = self.flatMapErr (std.Value.check' self);

        and =
          other:
          self.match {
            Ok = std.Function.const other;
            inherit (self) Err;
          };

        alt =
          other: res:
          res
          |> self.match {
            Ok = std.Function.const res;
            Err = std.Function.const other;
          };

        or = std.doc "Returns the first `Ok` (alias of `Result.alt`, symmetric with `Option.or`)." self.alt;

        swap = self.match {
          Ok = self.Err;
          Err = self.Ok;
        };

        toListErr = self.match {
          Ok = std.Function.const std.List.empty;
          Err = std.List.pure;
        };
      }
      )
    );
}
