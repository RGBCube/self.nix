{ std, ... }:
{
  std.Result = std.Value.Parameterized (R: R std.Any std.Any) (
    ok: err:
    std.Function.fix (
      Result:
      std.Value.Variant { inherit (Result) Ok Err; }
      // {
        Ok = std.Value.Data "std.Result.Ok" ok;
        Err = std.Value.Data "std.Result.Err" err;

        map =
          f:
          Result.match {
            Ok = value: Result.Ok (f value);
            inherit (Result) Err;
          };

        flatMap =
          f:
          Result.match {
            Ok = f;
            inherit (Result) Err;
          };
      }
    )
  );
}
