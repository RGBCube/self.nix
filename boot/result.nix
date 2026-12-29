{ std, ... }:
let
  mkResult =
    ok: err:
    std.trivial.fix (
      Result:
      std.Type.Variant { inherit (Result) Ok Err; }
      // {
        Ok = std.Type.Data "std.Result.Ok" ok;
        Err = std.Type.Data "std.Result.Err" err;

        any =
          pred:
          Result.match {
            Ok = pred;
            Err = std.trivial.const false;
          };

        all =
          pred:
          Result.match {
            Ok = pred;
            Err = std.trivial.const true;
          };

        toOption = Result.match {
          Ok = std.Option.Some;
          Err = std.trivial.const std.Option.None;
        };

        unwrap' = Result.match {
          Ok = std.trivial.id;
          Err = error: throw "Result.unwrap': ${toString error}";
        };

        expect' =
          msg:
          Result.match {
            Ok = std.trivial.id;
            Err = error: throw "${msg}: ${toString error}";
          };

        unwrapErr' = Result.match {
          Ok = std.trivial.const (throw "Result.unwrapErr': called on Ok");
          Err = std.trivial.id;
        };

        unwrapOr =
          default:
          Result.match {
            Ok = std.trivial.id;
            Err = std.trivial.const default;
          };

        map =
          f:
          Result.match {
            Ok = value: Result.Ok (f value);
            inherit (Result) Err;
          };

        mapErr =
          f:
          Result.match {
            inherit (Result) Ok;
            Err = error: Result.Err (f error);
          };

        mapOr =
          default: f:
          Result.match {
            Ok = f;
            Err = std.trivial.const default;
          };

        flatMap =
          f:
          Result.match {
            Ok = f;
            inherit (Result) Err;
          };

        flatten = Result.flatMap (std.Type.check' std.Result);

        toList = Result.match {
          Ok = std.List.once;
          Err = std.trivial.const std.List.empty;
        };
      }
    );
in
{
  std.Result = {
    type- = mkResult std.Any std.Any;
    __functor =
      self: ok: err:
      self // mkResult ok err;
  };
}
