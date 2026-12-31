{ std }:
std.document ''
  Accumulating validation (`Valid | Invalid`), an `Applicable` (NOT a `Chainable`) that collects ALL errors using a `Combinable` (default `std.List`).
  Call `std.Validation combinable` for a custom error combinable (e.g. `std.Validation std.String`).
''
<| std.object (
  self:
  std.test.suite {
    applicable- = (std.metadataOf' std.Applicable).std.test.spec;
    fallback- = (std.metadataOf' std.Fallback).std.test.spec;
    traversable- = (std.metadataOf' std.Traversable).std.test.spec;

    target = self;
    values = [
      (self.Valid 3)
      (self.Invalid [ "e1" ])
    ];
    sample = 5;
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
    lifted1 = self.Valid (std.Integer.add 10);
    lifted2 = self.Valid (std.Integer.mul 3);

    cases = {
      diamondFunctorVoid = (self.Valid 42 |> self.void) |> std.test.eq (self.Valid std.Unit);
      accumulatesAllErrors =
        let
          checkPort =
            port:
            if (port |> std.Integer.gte 1) && (port |> std.Integer.lte 65535) then
              self.Valid port
            else
              self.Invalid [ "bad port" ];
          checkHost =
            host: if !std.String.isEmpty host then self.Valid host else self.Invalid [ "empty host" ];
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
          stringValidation = self std.String;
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
          && (self.Valid 4 |> self.mapOr 0 (std.Integer.mul 2)) == 8
          && (self.Invalid [ "e" ] |> self.mapInvalidOr 0 std.List.length) == 1
          && (self.Invalid [ "e" ] |> self.anyInvalid (list: !std.List.isEmpty list))
          && (self.Valid 4 |> self.allInvalid (std.Function.const false))
          && (self.Valid 1 |> self.and (self.Valid 2)) == self.Valid 2
          && (self.Valid 4 |> self.swap) == self.Invalid 4
        )
        |> std.test.ok;
    };
  }
  <|
    std.merge
      (std.callable (
        combinable:
        std.evaluate {
          validation- = self;
          inherit combinable;
        }
      ))
      {
        applicable- = std.Applicable;
        fallback- = std.Fallback;
        traversable- = std.Traversable;
        variant- = std.Value.Variant { inherit (self) Valid Invalid; };

        combinable = std.List;

        Valid = std.Value.Data "std.Validation.Valid" std.Any;
        Invalid = std.Value.Data "std.Validation.Invalid" std.Any;

        pure = self.Valid;

        mapBoth =
          validFn: invalidFn:
          self.match {
            Valid = value: self.Valid (validFn value);
            Invalid = err: self.Invalid (invalidFn err);
          };

        map = fn: self.mapBoth fn std.Function.id;
        mapInvalid = fn: self.mapBoth std.Function.id fn;

        or =
          other:
          self.match {
            Valid = self.Valid;
            Invalid = std.Function.const other;
          };

        apply =
          wrapped: wrappedFn:
          wrappedFn
          |> self.match {
            Valid = fn: wrapped |> self.map fn;
            Invalid =
              err1:
              wrapped
              |> self.match {
                Valid = std.Function.const (self.Invalid err1);
                Invalid = err2: self.Invalid (err1 |> self.combinable.combine err2);
              };
          };

        fold =
          init: fn:
          self.match {
            Valid = value: fn init value;
            Invalid = std.Function.const init;
          };

        traverse =
          applicable: fn:
          self.match {
            Valid = value: fn value |> applicable.map self.Valid;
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
          Invalid = err: throw "std.Validation.unwrap': ${std.__builtins.toString err}";
        };

        expect' =
          message:
          self.match {
            Valid = std.Function.id;
            Invalid = err: throw "${message}: ${std.__builtins.toString err}";
          };

        unwrapInvalid' = self.match {
          Valid = std.Function.const (throw "std.Validation.unwrapInvalid': called on Valid");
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
          default: fn:
          self.match {
            Valid = fn;
            Invalid = std.Function.const default;
          };

        mapInvalidOr =
          default: fn:
          self.match {
            Valid = std.Function.const default;
            Invalid = fn;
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
)
