{ std, ... }:
let
  mkResult =
    ok: err:
    std.Function.fix (
      Result:
      std.Value.Variant { inherit (Result) Ok Err; }
      // {
        Ok = std.Value.Data "std.Result.Ok" ok;
        Err = std.Value.Data "std.Result.Err" err;

        any =
          pred:
          Result.match {
            Ok = pred;
            Err = std.Function.const false;
          };

        all =
          pred:
          Result.match {
            Ok = pred;
            Err = std.Function.const true;
          };

        toOption = Result.match {
          Ok = std.Option.Some;
          Err = std.Function.const std.Option.None;
        };

        unwrap' = Result.match {
          Ok = std.Function.id;
          Err = error: throw "Result.unwrap': ${toString error}";
        };

        expect' =
          msg:
          Result.match {
            Ok = std.Function.id;
            Err = error: throw "${msg}: ${toString error}";
          };

        unwrapErr' = Result.match {
          Ok = std.Function.const (throw "Result.unwrapErr': called on Ok");
          Err = std.Function.id;
        };

        unwrapOr =
          default:
          Result.match {
            Ok = std.Function.id;
            Err = std.Function.const default;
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
            Err = std.Function.const default;
          };

        flatMap =
          f:
          Result.match {
            Ok = f;
            inherit (Result) Err;
          };

        flatten = Result.flatMap (std.Value.check' std.Result);

        toList = Result.match {
          Ok = std.List.pure;
          Err = std.Function.const std.List.empty;
        };
      }
    );
in
{
  std.Result = std.Value.Parameterized (R: R std.Any std.Any) mkResult;
}
