{ std }:
std.document ''
  Fallible value contract (`std.Result.Ok` or `std.Result.Err`, callable as `std.Result Ok Err`, `Chainable`, `Fallback`, `Traversable`).
''
<| std.alias [ "Either" ]
<| std.define (
  self:
  std.test {
    chainable- = std.test.of' std.Chainable;
    fallback- = std.test.of' std.Fallback;
    traversable- = std.test.of' std.Traversable;

    target = self;
    values = [
      (self.Ok 3)
      (self.Err "e")
    ];
    sample = 5;
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
    lifted1 = self.Ok (std.Integer.add 10);
    lifted2 = self.Ok (std.Integer.mul 2);
    bind1 =
      value:
      value
      |> std.Integer.gt 0
      |> std.Bool.branch (self.Ok (value |> std.Integer.add 1)) (self.Err "neg");
    bind2 = value: self.Ok (value |> std.Integer.mul 2);

    cases = {
      sequenceOk =
        [
          (self.Ok 1)
          (self.Ok 2)
        ]
        |> std.List.sequence self
        |> std.test.eq (
          self.Ok [
            1
            2
          ]
        );
      sequenceErr =
        [
          (self.Ok 1)
          (self.Err "bad")
        ]
        |> std.List.sequence self
        |> std.test.eq (self.Err "bad");
      isOkAndIsErr =
        (self.Ok 1 |> self.isOk)
        && !(self.Err "e" |> self.isOk)
        && (self.Err "e" |> self.isErr)
        && !(self.Ok 1 |> self.isErr)
        |> std.test.ok;
      unwrapOkOrErr =
        (self.Ok 5 |> self.unwrapOkOrErr) + (self.Err 3 |> self.unwrapOkOrErr) |> std.test.eq 8;
      swap = self.Ok 1 |> self.swap |> std.test.eq (self.Err 1);
      fromOptionSome = std.Option.Some 7 |> self.fromOption "missing" |> std.test.eq (self.Ok 7);
      fromOptionNone = std.Option.None |> self.fromOption "missing" |> std.test.eq (self.Err "missing");
      toAndFromValidation =
        (self.Ok 4 |> self.toValidation) == std.Validation.Valid 4
        && (self.Err "e" |> self.toValidation) == std.Validation.Invalid "e"
        && (std.Validation.Valid 4 |> self.fromValidation) == self.Ok 4
        && (std.Validation.Invalid "e" |> self.fromValidation) == self.Err "e"
        |> std.test.ok;
      toListErr = self.Err "e" |> self.toListErr |> std.test.eq [ "e" ];
      mapAndTraverseCases =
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
          (self.Err "e" |> self.traverseCases std.Option { Err = text: std.Option.Some "${text}!"; })
          == std.Option.Some (self.Err "e!")
        |> std.test.ok;
    };
  }
  <|
    std.Contract.Parameterized (Result: Result std.Any std.Any) (
      ok: err:
      std.Function.fix (
        Result:
        std.Contract.Variant { inherit (Result) Ok Err; }
        // {
          Ok = std.Contract.Data "std.Result.Ok" ok;
          Err = std.Contract.Data "std.Result.Err" err;
        }
      )
    )
    // {
      chainable- = std.Chainable;
      fallback- = std.Fallback;
      traversable- = std.Traversable;

      pure = self.Ok;

      isOk = result: !(self.isEmpty result);
      isErr = self.isEmpty;

      mapBoth =
        std.alias [ "bimap" ]
        <| (
          okFn: errFn:
          self.match {
            Ok = value: self.Ok (okFn value);
            Err = err: self.Err (errFn err);
          }
        );

      map = fn: self.mapBoth fn std.Function.id;
      mapErr = fn: self.mapBoth std.Function.id fn;

      flatMap =
        fn:
        self.match {
          Ok = fn;
          inherit (self) Err;
        };

      toOption = self.match {
        Ok = std.Option.Some;
        Err = std.Function.const std.Option.None;
      };

      fromOption = std.document "Converts `Option<T>` into `Result<T, E>` using `err` for `None` (dual of `std.Result.toOption`)." std.Option.toResult;

      toValidation =
        std.document "Converts `Result<T, E>` into `Validation<T, E>` (dual of `std.Result.fromValidation`)."
          std.Validation.fromResult;

      fromValidation =
        std.document "Converts `Validation<T, E>` into `Result<T, E>` (dual of `std.Result.toValidation`)."
          std.Validation.toResult;

      unwrap' = self.expect' "std.Result.unwrap'";

      expect' =
        message:
        self.match {
          Ok = std.Function.id;
          Err =
            err:
            throw "${message}: ${
              err |> std.Contract.lte std.String |> std.Bool.branch err (std.Contract.describe err)
            }";
        };

      unwrapErr' = self.match {
        Ok = std.Function.const (throw "std.Result.unwrapErr': called on Ok");
        Err = std.Function.id;
      };

      unwrapOr =
        std.alias [ "unwrapOrElse" ]
        <| (
          default:
          self.match {
            Ok = std.Function.id;
            Err = std.Function.const default;
          }
        );

      mapOr =
        std.alias [ "mapOrElse" ]
        <| (
          default: fn:
          self.match {
            Ok = fn;
            Err = std.Function.const default;
          }
        );

      fold =
        init: fn:
        self.match {
          Ok = value: fn init value;
          Err = std.Function.const init;
        };

      traverse =
        applicable: fn:
        self.match {
          Ok = value: fn value |> applicable.map self.Ok;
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

      isOkAndIsErr =
        (self.Ok 1 |> self.isOk)
        && !(self.Err "e" |> self.isOk)
        && (self.Err "e" |> self.isErr)
        && !(self.Ok 1 |> self.isErr)
        |> std.test.ok;
      unwrapOkOrErr = self.match {
        Ok = std.Function.id;
        Err = std.Function.id;
      };

      mapErrOr =
        default: fn:
        self.match {
          Ok = std.Function.const default;
          Err = fn;
        };

      flatMapErr =
        std.alias [ "orElse" ]
        <| (
          fn:
          self.match {
            inherit (self) Ok;
            Err = fn;
          }
        );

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
