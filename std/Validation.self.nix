{ self, std, ... }:
std.document ''
  Accumulating validation (`Valid | Invalid`), an `Applicable` (NOT a `Chainable`) that collects ALL errors using an error `Combinable` (default `std.List`).
  Use `std.Validation.of Combinable` for a custom error combinable (e.g. `std.String` or `std.List`).
''
<| std.test.suite {
  applicable- = (std.metadataOf std.Applicable).std.test.spec;
  fallback- = (std.metadataOf std.Fallback).std.test.spec;
  traversable- = (std.metadataOf std.Traversable).std.test.spec;

  target = self;
  values = [
    (self.Valid 3)
    (self.Invalid [ "e1" ])
  ];
  x = 5;
  f = std.Integer.add 1;
  g = std.Integer.mul 2;
  u = self.Valid (std.Integer.add 10);
  v = self.Valid (std.Integer.mul 3);

  cases = {
    diamondFunctorVoid = (self.Valid 42 |> self.void) |> std.test.eq (self.Valid std.Unit);
    accumulatesAllErrors =
      let
        checkPort = p: if p >= 1 && p <= 65535 then self.Valid p else self.Invalid [ "bad port" ];
        checkHost = h: if !std.String.isEmpty h then self.Valid h else self.Invalid [ "empty host" ];
        result =
          self.pure (host: port: { inherit host port; })
          |> self.apply (checkHost "")
          |> self.apply (checkPort 99999);
      in
      result
      |> std.test.eq (
        self.Invalid [
          "empty host"
          "bad port"
        ]
      );
    succeedsWhenAllValid =
      let
        result =
          self.pure (host: port: { inherit host port; })
          |> self.apply (self.Valid "localhost")
          |> self.apply (self.Valid 8080);
      in
      result
      |> std.test.eq (
        self.Valid {
          host = "localhost";
          port = 8080;
        }
      );
    customCombinable =
      let
        stringValidation = self.of std.String;
      in
      (stringValidation.Invalid "a;" |> stringValidation.apply (stringValidation.Invalid "b"))
      |> std.test.eq (stringValidation.Invalid "a;b");
    conversionsAndUnwrap =
      (
        (self.Valid 4 |> self.toOption) == std.Option.Some 4
        && (self.Invalid [ "e" ] |> self.toOption) == std.Option.None
        && (self.Invalid [ "e" ] |> self.toOptionErr) == std.Option.Some [ "e" ]
        && (self.Valid 4 |> self.toOptionErr) == std.Option.None
        && (self.Invalid [ "e" ] |> self.toListErr) == [ [ "e" ] ]
        && (self.Invalid [ "e" ] |> self.unwrapOr 9) == 9
        && (self.Valid 4 |> self.unwrapErrOr [ "d" ]) == [ "d" ]
        && (self.Valid 4 |> self.unwrap') == 4
        && (self.Invalid [ "e" ] |> self.unwrapErr') == [ "e" ]
        && (self.Invalid [ "e" ] |> self.expectErr' "boom") == [ "e" ]
        && (self.Valid 4 |> self.mapOr 0 (x: x * 2)) == 8
        && (self.Invalid [ "e" ] |> self.mapErrOr 0 std.List.length) == 1
        && (self.Invalid [ "e" ] |> self.anyErr (xs: !std.List.isEmpty xs))
        && (self.Valid 4 |> self.allErr (std.Function.const false))
        && (self.Valid 1 |> self.and (self.Valid 2)) == self.Valid 2
        && (self.Valid 4 |> self.swap) == self.Invalid 4
      )
      |> std.test.ok;
  };
}
<| {
  applicable- = std.Applicable;
  fallback- = std.Fallback;
  traversable- = std.Traversable;
  variant- = std.Value.Variant { inherit (self) Valid Invalid; };

  errCombinable = std.List;

  of = std.document "Constructs a `Validation` applicable accumulating errors via `ErrCombinable`." (
    ErrCombinable: self |> std.fork { errCombinable = ErrCombinable; }
  );

  Valid = std.Value.Data "std.Validation.Valid" std.Any;
  Invalid = std.Value.Data "std.Validation.Invalid" std.Any;

  pure = self.Valid;

  mapBoth =
    f: g:
    self.match {
      Valid = v: self.Valid (f v);
      Invalid = e: self.Invalid (g e);
    };

  map = f: self.mapBoth f std.Function.id;
  mapErr = g: self.mapBoth std.Function.id g;

  or =
    other:
    self.match {
      Valid = self.Valid;
      Invalid = std.Function.const other;
    };

  apply =
    va: vf:
    vf
    |> self.match {
      Valid = f: va |> self.map f;
      Invalid =
        e1:
        va
        |> self.match {
          Valid = std.Function.const (self.Invalid e1);
          Invalid = e2: self.Invalid (e1 |> self.errCombinable.combine e2);
        };
    };

  fold =
    init: f:
    self.match {
      Valid = x: f init x;
      Invalid = std.Function.const init;
    };

  traverse =
    applicable: f:
    self.match {
      Valid = x: f x |> applicable.map self.Valid;
      Invalid = err: applicable.pure (self.Invalid err);
    };

  toOption = self.match {
    Valid = std.Option.Some;
    Invalid = std.Function.const std.Option.None;
  };

  toResult = self.match {
    Valid = std.Result.Ok;
    Invalid = std.Result.Err;
  };

  fromResult = std.Result.match {
    Ok = self.Valid;
    Err = self.Invalid;
  };

  fromOption =
    err:
    std.Option.match {
      Some = self.Valid;
      None = std.Function.const (self.Invalid err);
    };

  unwrapOr =
    default:
    self.match {
      Valid = std.Function.id;
      Invalid = std.Function.const default;
    };

  unwrap' = self.match {
    Valid = std.Function.id;
    Invalid = err: throw "Validation.unwrap': ${toString err}";
  };

  expect' =
    message:
    self.match {
      Valid = std.Function.id;
      Invalid = err: throw "${message}: ${toString err}";
    };

  unwrapErr' = self.match {
    Valid = std.Function.const (throw "Validation.unwrapErr': called on Valid");
    Invalid = std.Function.id;
  };

  expectErr' =
    message:
    self.match {
      Valid = std.Function.const (throw message);
      Invalid = std.Function.id;
    };

  unwrapErrOr =
    default:
    self.match {
      Valid = std.Function.const default;
      Invalid = std.Function.id;
    };

  mapOr =
    default: f:
    self.match {
      Valid = f;
      Invalid = std.Function.const default;
    };

  mapErrOr =
    default: f:
    self.match {
      Valid = std.Function.const default;
      Invalid = f;
    };

  toOptionErr = self.match {
    Valid = std.Function.const std.Option.None;
    Invalid = std.Option.Some;
  };

  toListErr = self.match {
    Valid = std.Function.const std.List.empty;
    Invalid = std.List.pure;
  };

  anyErr =
    pred:
    self.match {
      Valid = std.Function.const false;
      Invalid = pred;
    };

  allErr =
    pred:
    self.match {
      Valid = std.Function.const true;
      Invalid = pred;
    };

  and =
    other:
    self.match {
      Valid = std.Function.const other;
      inherit (self) Invalid;
    };

  swap = self.match {
    Valid = self.Invalid;
    Invalid = self.Valid;
  };
}
