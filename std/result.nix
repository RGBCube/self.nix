{ std, ... }:
{
  std.Result =
    std.doc ''
      Fallible value (`std.Result.Ok` or `std.Result.Err`), callable as `std.Result OkT ErrT`.
    ''
    <| (
      std.trivial.functor (
        ok: err:
        std.Type.Variant {
          Ok = std.Result.Ok ok;
          Err = std.Result.Err err;
        }
      )
      // std.Type.Variant {
        inherit (std.Result) Ok Err;
      }
      // {
        Ok = std.Type.Data "std.Result.Ok" std.Any;
        Err = std.Type.Data "std.Result.Err" std.Any;

        any =
          pred:
          std.Result.match {
            Ok = pred;
            Err = std.trivial.const false;
          };

        all =
          pred:
          std.Result.match {
            Ok = pred;
            Err = std.trivial.const true;
          };

        anyErr =
          pred:
          std.Result.match {
            Ok = std.trivial.const false;
            Err = pred;
          };

        allErr =
          pred:
          std.Result.match {
            Ok = std.trivial.const true;
            Err = pred;
          };

        collect = std.List.fold (std.Result.Ok std.List.empty) (
          acc: res: acc |> std.Result.flatMap (xs: res |> std.Result.map (x: xs ++ [ x ]))
        );

        toOption = std.Result.match {
          Ok = std.Option.Some;
          Err = std.trivial.const std.Option.None;
        };

        toOptionErr = std.Result.match {
          Ok = std.trivial.const std.Option.None;
          Err = std.Option.Some;
        };

        unwrap' = std.Result.match {
          Ok = std.trivial.id;
          Err = error: throw "Result.unwrap': ${toString error}";
        };

        expect' =
          msg:
          std.Result.match {
            Ok = std.trivial.id;
            Err = error: throw "${msg}: ${toString error}";
          };

        unwrapErr' = std.Result.match {
          Ok = std.trivial.const (throw "Result.unwrapErr': called on Ok");
          Err = std.trivial.id;
        };

        expectErr' =
          msg:
          std.Result.match {
            Ok = std.trivial.const (throw msg);
            Err = std.trivial.id;
          };

        unwrapOr =
          default:
          std.Result.match {
            Ok = std.trivial.id;
            Err = std.trivial.const default;
          };

        unwrapErrOr =
          default:
          std.Result.match {
            Ok = std.trivial.const default;
            Err = std.trivial.id;
          };

        unwrapOkOrErr = std.Result.match {
          Ok = std.trivial.id;
          Err = std.trivial.id;
        };

        map =
          f:
          std.Result.match {
            Ok = value: std.Result.Ok (f value);
            Err = std.Result.Err;
          };

        mapErr =
          f:
          std.Result.match {
            Ok = std.Result.Ok;
            Err = error: std.Result.Err (f error);
          };

        mapOr =
          default: f:
          std.Result.match {
            Ok = f;
            Err = std.trivial.const default;
          };

        mapErrOr =
          default: f:
          std.Result.match {
            Ok = std.trivial.const default;
            Err = f;
          };

        flatMap =
          f:
          std.Result.match {
            Ok = f;
            Err = std.Result.Err;
          };

        flatMapErr =
          f:
          std.Result.match {
            Ok = std.Result.Ok;
            Err = f;
          };

        flatten = std.Result.flatMap (std.Type.check' std.Result);

        flattenErr = std.Result.flatMapErr (std.Type.check' std.Result);

        and =
          other:
          std.Result.match {
            Ok = std.trivial.const other;
            Err = std.Result.Err;
          };

        or =
          other: res:
          res
          |> std.Result.match {
            Ok = std.trivial.const res;
            Err = std.trivial.const other;
          };

        swap = std.Result.match {
          Ok = std.Result.Err;
          Err = std.Result.Ok;
        };

        toList = std.Result.match {
          Ok = std.List.once;
          Err = std.trivial.const std.List.empty;
        };

        toListErr = std.Result.match {
          Ok = std.trivial.const std.List.empty;
          Err = std.List.once;
        };
      }
    );
}
