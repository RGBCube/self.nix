{ std, ... }:
{
  std.Function =
    std.doc ''
      Nix lambda value schema (`Adapter`) and core function combinators (`id`, `const`, `callable`, `flip`, `compose`, `pipe`, `fix`, `adapt`).
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        adapter- = std.test.specOf std.Adapter;
        target = self;
        values = [
          (x: x + 1)
          (x: x * 2)
        ];
        inputs = [
          (-2)
          0
          3
        ];
        pre1 = x: x + 2;
        pre2 = x: x * 3;
        post1 = x: x - 1;
        post2 = x: x * 4;

        cases = {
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
          branchAndApplyIf =
            (
              (5 |> self.branch true (x: x + 1) (x: x - 1)) == 6
              && (5 |> self.branch false (x: x + 1) (x: x - 1)) == 4
              && ((-3) |> self.branchBy (x: x < 0) (x: -x) self.id) == 3
              && (5 |> self.applyIf true (x: x * 2)) == 10
              && (5 |> self.applyIf false (x: x * 2)) == 5
              && (5 |> self.applyIfNot false (x: x * 2)) == 10
              && (5 |> self.applyIfNot true (x: x * 2)) == 5
              && ((-3) |> self.applyIfBy (x: x < 0) (x: -x)) == 3
              && (3 |> self.applyIfBy (x: x < 0) (x: -x)) == 3
              && (3 |> self.applyIfNotBy (x: x < 0) (x: x + 1)) == 4
              && ((-3) |> self.applyIfNotBy (x: x < 0) (x: x + 1)) == (-3)
            )
            |> std.test.ok;
        };
      }
      <| {
        value- = std.Value.Atom "std.Function";
        adapter- = std.Adapter;

        adapt =
          pre: post: fn: x:
          post (fn (pre x));

        pipe =
          std.doc "Left-to-right function composition (`pipe f g x == g (f x)`, dual of `Function.compose`)."
            (
              f: g: x:
              g (f x)
            );

        branch =
          std.doc
            "Applies `consequence` to `x` if `cond` is true, else `alternative` (`x |> Function.branch cond consequence alternative`)."
            (
              cond: consequence: alternative: x:
              cond |> std.Bool.branch (consequence x) (alternative x)
            );

        branchBy =
          std.doc
            "Applies `consequence` to `x` if `pred x` is true, else `alternative` (`x |> Function.branchBy pred consequence alternative`)."
            (
              pred: consequence: alternative: x:
              pred x |> std.Bool.branch (consequence x) (alternative x)
            );

        applyIf = std.doc "Applies `f` to `x` when `cond` is true, otherwise returns `x` unchanged." (
          cond: f: self.branch cond f self.id
        );

        applyIfNot = std.doc "Applies `f` to `x` when `cond` is false, otherwise returns `x` unchanged." (
          cond: f: self.branch cond self.id f
        );

        applyIfBy = std.doc "Applies `f` to `x` when `pred x` is true, otherwise returns `x` unchanged." (
          pred: f: self.branchBy pred f self.id
        );

        applyIfNotBy =
          std.doc "Applies `f` to `x` when `pred x` is false, otherwise returns `x` unchanged."
            (pred: f: self.branchBy pred self.id f);
      }
    );
}
