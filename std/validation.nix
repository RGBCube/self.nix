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
              applicative- = std.Applicative.Trait;
              traversable- = std.Traversable.Trait;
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
            }
          );
      in
      std.test.suite {
        laws =
          let
            V = self;
          in
          {
            applicative = std.Applicative.laws V {
              values = [
                (V.Valid 3)
                (V.Invalid [ "e1" ])
              ];
              f = x: x + 1;
              g = x: x * 2;
              x = 5;
              u = V.Valid (x: x + 10);
              v = V.Valid (x: x * 3);
            };
            foldable = std.Foldable.laws V {
              values = [
                (V.Valid 3)
                (V.Invalid [ "e" ])
              ];
              f = x: x * 2;
            };
            traversable = std.Traversable.laws V {
              values = [
                (V.Valid 3)
                (V.Invalid [ "e" ])
              ];
            };
          };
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
