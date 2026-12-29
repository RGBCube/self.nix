{ std, ... }:
{
  std.Validation =
    std.doc ''
      Accumulating validation (`Valid | Invalid`), an `Applicative` (NOT a `Monad`) that collects ALL errors using an error `Semigroup` (default `std.List`).
      Use `std.Validation.of Semigroup` for a custom error semigroup (e.g. `std.String` or `std.List`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        applicative- = std.test.specOf std.Applicative;
        alt- = std.test.specOf std.Alt;
        bifunctor- = std.test.specOf std.Bifunctor;
        traversable- = std.test.specOf std.Traversable;

        target = self;
        values = [
          (self.Valid 3)
          (self.Invalid [ "e1" ])
        ];
        x = 5;
        f = x: x + 1;
        g = x: x * 2;
        secondF = xs: xs ++ [ "!" ];
        secondG = xs: xs ++ [ "?" ];
        u = self.Valid (x: x + 10);
        v = self.Valid (x: x * 3);

        cases = {
          diamondFunctorVoid = (self.Valid 42 |> self.void) |> std.test.eq (self.Valid std.Unit);
          accumulatesAllErrors =
            let
              checkPort = p: if p >= 1 && p <= 65535 then self.Valid p else self.Invalid [ "bad port" ];
              checkHost = h: if !std.String.isEmpty h then self.Valid h else self.Invalid [ "empty host" ];
              res =
                self.pure (host: port: { inherit host port; })
                |> self.ap (checkHost "")
                |> self.ap (checkPort 99999);
            in
            res
            |> std.test.eq (
              self.Invalid [
                "empty host"
                "bad port"
              ]
            );
          succeedsWhenAllValid =
            let
              res =
                self.pure (host: port: { inherit host port; })
                |> self.ap (self.Valid "localhost")
                |> self.ap (self.Valid 8080);
            in
            res
            |> std.test.eq (
              self.Valid {
                host = "localhost";
                port = 8080;
              }
            );
          customSemigroup =
            let
              V = self.of std.String;
            in
            (V.Invalid "a;" |> V.ap (V.Invalid "b")) |> std.test.eq (V.Invalid "a;b");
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
        applicative- = std.Applicative;
        alt- = std.Alt;
        bifunctor- = std.Bifunctor;
        traversable- = std.Traversable;
        variant- = std.Value.Variant { inherit (self) Valid Invalid; };

        errSemigroup = std.List;

        of = std.doc "Constructs a `Validation` applicative accumulating errors via `ErrSemigroup`." (
          ErrSemigroup: self |> std.fork { errSemigroup = ErrSemigroup; }
        );

        Valid = std.Value.Data "std.Validation.Valid" std.Any;
        Invalid = std.Value.Data "std.Validation.Invalid" std.Any;

        pure = self.Valid;

        bimap =
          f: g:
          self.match {
            Valid = v: self.Valid (f v);
            Invalid = e: self.Invalid (g e);
          };

        map = self.first;
        mapErr = self.second;

        alt =
          other: val:
          val
          |> self.match {
            Valid = std.Function.const val;
            Invalid = std.Function.const other;
          };

        or = std.doc "Returns the first `Valid` (alias of `Validation.alt`)." self.alt;

        ap =
          va: vf:
          vf
          |> self.match {
            Valid = f: va |> self.map f;
            Invalid =
              e1:
              va
              |> self.match {
                Valid = std.Function.const (self.Invalid e1);
                Invalid = e2: self.Invalid (e1 |> self.errSemigroup.append e2);
              };
          };

        fold =
          init: f:
          self.match {
            Valid = x: f init x;
            Invalid = std.Function.const init;
          };

        traverse =
          A: f:
          self.match {
            Valid = x: f x |> A.map self.Valid;
            Invalid = e: A.pure (self.Invalid e);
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
          msg:
          self.match {
            Valid = std.Function.id;
            Invalid = err: throw "${msg}: ${toString err}";
          };

        unwrapErr' = self.match {
          Valid = std.Function.const (throw "Validation.unwrapErr': called on Valid");
          Invalid = std.Function.id;
        };

        expectErr' =
          msg:
          self.match {
            Valid = std.Function.const (throw msg);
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
    );
}
