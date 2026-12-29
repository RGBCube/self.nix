{ std, ... }:
{
  std.trivial = std.object (
    { self, std, ... }:
    std.test.suite {
      id = (42 |> self.id) |> std.test.eq 42;
      const = (self.const 7 "ignored") |> std.test.eq 7;
      callable =
        let
          inc = self.callable (x: x + 1) // {
            step = 1;
          };
        in
        ((inc 41 == 42) && inc.step == 1) |> std.test.ok;
      flip = (self.flip (a: b: "${a}-${b}") "b" "a") |> std.test.eq "a-b";
      compose = (self.compose (x: x * 2) (x: x + 1) 4) |> std.test.eq 10;
      fix =
        let
          fact = self.fix (f: n: if n <= 1 then 1 else n * f (n - 1));
        in
        (fact 5) |> std.test.eq 120;
      throwIfFalse = (42 |> self.throwIf false "boom") |> std.test.eq 42;
      throwIfTrue = std.test.throws (42 |> self.throwIf true "boom");
    }
    <| { }
  );
}
