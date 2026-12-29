{ std, ... }:
{
  std.Validation =
    std.doc ''
      Accumulating validation (`Valid | Invalid`), an `Applicative` (NOT a `Monad`) that collects ALL errors using an error `Semigroup` (default `std.List`).
      Use `std.Validation.of Semigroup` for a custom error semigroup (e.g. `std.String` or `std.List`).
    ''
    <| std.object (
      { self, std, ... }:
      let
        mkWith =
          ErrSemigroup:
          std.object (
            { self, std, ... }:
            {
              applicative- = std.Applicative;
              traversable- = std.Traversable;
              variant- = std.Value.Variant { inherit (self) Valid Invalid; };

              Valid = std.Value.Data "std.Validation.Valid" std.Any;
              Invalid = std.Value.Data "std.Validation.Invalid" std.Any;

              pure = self.Valid;

              map =
                f:
                self.match {
                  Valid = v: self.Valid (f v);
                  inherit (self) Invalid;
                };

              mapErr =
                f:
                self.match {
                  inherit (self) Valid;
                  Invalid = e: self.Invalid (f e);
                };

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
                      Invalid = e2: self.Invalid (e1 |> ErrSemigroup.append e2);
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

              swap = self.match {
                Valid = self.Invalid;
                Invalid = self.Valid;
              };
            }
          );
      in
      std.test.suite {
        laws =
          let
            V = self;
            fixture = {
              values = [
                (V.Valid 3)
                (V.Invalid [ "e1" ])
              ];
              x = 5;
              f = x: x + 1;
              g = x: x * 2;
              u = V.Valid (x: x + 10);
              v = V.Valid (x: x * 3);
            };
          in
          {
            applicative = std.test.laws std.Applicative V fixture;
            traversable = std.test.laws std.Traversable V fixture;
          };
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
            && (self.Invalid [ "e" ] |> self.unwrapOr 9) == 9
            && (self.Valid 4 |> self.unwrap') == 4
            && (self.Invalid [ "e" ] |> self.unwrapErr') == [ "e" ]
            && (self.Valid 4 |> self.swap) == self.Invalid 4
          )
          |> std.test.ok;
      }
      <| {
        default- = mkWith std.List;
        of = std.doc "Constructs a `Validation` applicative accumulating errors via `ErrSemigroup`." (
          ErrSemigroup:
          std.kernel.runtime.evalObject {
            inherit (std.reflect self) baseStd root;
            parent = std.Option.Some self;
            path = (std.reflect self).path ++ [ "<of>" ];
            defs = mkWith ErrSemigroup |> std.kernel.def.flatten { };
          }
        );
      }
    );
}
