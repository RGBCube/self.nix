{ self, std, ... }:
std.document ''
  Fallible value (`std.Result.Ok` or `std.Result.Err`, callable as `std.Result OkT ErrT`, `Chainable`, `Fallback`, `Traversable`).
''
<| std.test.suite {
  chainable- = (std.metadataOf std.Chainable).std.test.spec;
  fallback- = (std.metadataOf std.Fallback).std.test.spec;
  traversable- = (std.metadataOf std.Traversable).std.test.spec;

  target = self;
  values = [
    (self.Ok 3)
    (self.Err "e")
  ];
  x = 5;
  f = std.Integer.add 1;
  g = std.Integer.mul 2;
  u = self.Ok (std.Integer.add 10);
  v = self.Ok (std.Integer.mul 2);
  bindF =
    x: (x |> std.Integer.gt 0) |> std.Bool.branch (self.Ok (x |> std.Integer.add 1)) (self.Err "neg");
  bindG = x: self.Ok (x |> std.Integer.mul 2);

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
    mapAndTraverseCases =
      (
        (
          self.Ok 3
          |> self.mapCases {
            Ok = std.Integer.mul 2;
            Err = std.String.toUpper;
          }
        ) == self.Ok 6
        &&
          (
            self.Err "e"
            |> self.mapCases {
              Ok = std.Integer.mul 2;
              Err = std.String.toUpper;
            }
          ) == self.Err "E"
        &&
          (self.Err "e" |> self.traverseCases std.Option { Err = s: std.Option.Some "${s}!"; })
          == std.Option.Some (self.Err "e!")
      )
      |> std.test.ok;
  };
}
<| (
  std.Value.Parameterized (Result: Result std.Any std.Any) (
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
    chainable- = std.Chainable;
    fallback- = std.Fallback;
    traversable- = std.Traversable;

    pure = self.Ok;

    mapBoth =
      f: g:
      self.match {
        Ok = value: self.Ok (f value);
        Err = error: self.Err (g error);
      };

    map = f: self.mapBoth f std.Function.id;
    mapErr = g: self.mapBoth std.Function.id g;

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

    fromOption = std.document "Converts `Option<T>` into `Result<T, E>` using `err` for `None` (dual of `Result.toOption`)." std.Option.toResult;

    unwrap' = self.match {
      Ok = std.Function.id;
      Err = error: throw "Result.unwrap': ${toString error}";
    };

    expect' =
      message:
      self.match {
        Ok = std.Function.id;
        Err = error: throw "${message}: ${toString error}";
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
      applicable: f:
      self.match {
        Ok = x: f x |> applicable.map self.Ok;
        Err = err: applicable.pure (self.Err err);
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
      message:
      self.match {
        Ok = std.Function.const (throw message);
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

    or =
      other:
      self.match {
        Ok = self.Ok;
        Err = std.Function.const other;
      };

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
