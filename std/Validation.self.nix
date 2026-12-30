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
        checkPort =
          port: if port >= 1 && port <= 65535 then self.Valid port else self.Invalid [ "bad port" ];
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
        && (self.Invalid [ "e" ] |> self.toOptionInvalid) == std.Option.Some [ "e" ]
        && (self.Valid 4 |> self.toOptionInvalid) == std.Option.None
        && (self.Invalid [ "e" ] |> self.toListInvalid) == [ [ "e" ] ]
        && (self.Invalid [ "e" ] |> self.unwrapOr 9) == 9
        && (self.Valid 4 |> self.unwrapInvalidOr [ "d" ]) == [ "d" ]
        && (self.Valid 4 |> self.unwrap') == 4
        && (self.Invalid [ "e" ] |> self.unwrapInvalid') == [ "e" ]
        && (self.Invalid [ "e" ] |> self.expectInvalid' "boom") == [ "e" ]
        && (self.Valid 4 |> self.mapOr 0 (x: x * 2)) == 8
        && (self.Invalid [ "e" ] |> self.mapInvalidOr 0 std.List.length) == 1
        && (self.Invalid [ "e" ] |> self.anyInvalid (xs: !std.List.isEmpty xs))
        && (self.Valid 4 |> self.allInvalid (std.Function.const false))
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

  invalidCombinable = std.List;

  of =
    std.document "Constructs a `Validation` applicable accumulating errors via `InvalidCombinable`."
      (InvalidCombinable: self |> std.fork { invalidCombinable = InvalidCombinable; });

  Valid = std.Value.Data "std.Validation.Valid" std.Any;
  Invalid = std.Value.Data "std.Validation.Invalid" std.Any;

  pure = self.Valid;

  mapBoth =
    f: g:
    self.match {
      Valid = v: self.Valid (f v);
      Invalid = err: self.Invalid (g err);
    };

  map = f: self.mapBoth f std.Function.id;
  mapInvalid = g: self.mapBoth std.Function.id g;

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
          Invalid = e2: self.Invalid (e1 |> self.invalidCombinable.combine e2);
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

  unwrapInvalid' = self.match {
    Valid = std.Function.const (throw "Validation.unwrapInvalid': called on Valid");
    Invalid = std.Function.id;
  };

  expectInvalid' =
    message:
    self.match {
      Valid = std.Function.const (throw message);
      Invalid = std.Function.id;
    };

  unwrapInvalidOr =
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

  mapInvalidOr =
    default: f:
    self.match {
      Valid = std.Function.const default;
      Invalid = f;
    };

  toOptionInvalid = self.match {
    Valid = std.Function.const std.Option.None;
    Invalid = std.Option.Some;
  };

  toListInvalid = self.match {
    Valid = std.Function.const std.List.empty;
    Invalid = std.List.pure;
  };

  anyInvalid =
    pred:
    self.match {
      Valid = std.Function.const false;
      Invalid = pred;
    };

  allInvalid =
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
