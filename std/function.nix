{ std, ... }:
{
  std.Function =
    std.doc ''
      Nix lambda value schema and core function combinators (`id`, `const`, `callable`, `flip`, `compose`, `pipe`, `fix`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        fitsLambda = (x: x) |> std.test.fits self;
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
        pipe = (self.pipe (x: x + 1) (x: x * 2) 4) |> std.test.eq 10;
        fix =
          let
            fact = self.fix (f: n: if n <= 1 then 1 else n * f (n - 1));
          in
          (fact 5) |> std.test.eq 120;
      }
      <| {
        value- = std.Value.Atom "std.Function";

        pipe = std.doc "Left-to-right function composition (`pipe f g x == g (f x)`, dual of `Function.compose`)." (
          f: g: x:
          g (f x)
        );
      }
    );
}
