{ std, ... }:
{
  std.Function =
    std.doc ''
      Unified callable value schema (`std.Function` matches raw lambdas and `__functor` objects; callable as `std.Function Arg Ret`), `Adapter`, core combinators (`id`, `const`, `flip`, `compose`, `pipe`, `chain`, `fanout`, `split`, `on`, `fix`, `adapt`, `branch*`, `applyIf*`), and composable typed function wrappers (`Typed`, `of`, `wrap`).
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
          fitsFunctor = { __functor = _: x: x; } |> std.test.fits self;
          id = (42 |> self.id) |> std.test.eq 42;
          const = (self.const 7 "ignored") |> std.test.eq 7;
          flip = (self.flip (a: b: "${a}-${b}") "b" "a") |> std.test.eq "a-b";
          compose = (self.compose (x: x * 2) (x: x + 1) 4) |> std.test.eq 10;
          pipe = (self.pipe (x: x + 1) (x: x * 2) 4) |> std.test.eq 10;
          chainFanoutSplitOn =
            (
              (
                4
                |> self.chain [
                  (x: x + 1)
                  (x: x * 2)
                  (x: x - 3)
                ]
              )
              == 7
              && (self.fanout (x: x + 1) (x: x * 2) 5)
              == {
                fst = 6;
                snd = 10;
              }
              && (self.split (x: x + 1) (x: x * 2) {
                fst = 3;
                snd = 4;
              })
              == {
                fst = 4;
                snd = 8;
              }
              && (self.on (a: b: a < b) (u: u.age) { age = 20; } { age = 30; })
            )
            |> std.test.ok;
          typedFunctionComposable =
            let
              inc = self.of std.Int std.Int (x: x + 1);
              dbl = self.of std.Int std.Int (x: x * 2);
              toStr = self.of std.Int std.String std.Int.toString;
              pipeline = self.Typed.chain [
                inc
                dbl
                toStr
              ];
              adapted = inc.adapt (s: s |> std.String.length) (n: n * 10);
            in
            (
              (pipeline 4 == "10")
              && (pipeline |> std.Value.lte (self std.Int std.String))
              && (pipeline |> std.Value.lte self)
              && ((toStr.compose inc) 5 == "6")
              && (adapted "abc" == 40)
              && ((self.wrap (x: x + 1)).pipe (x: x * 3) 2 == 9)
              && ((self.wrap inc) |> std.Value.lte (self std.Int std.Int))
              && !(builtins.tryEval (pipeline "bad")).success
              && !(builtins.tryEval (inc.pipe (self.of std.String std.String std.String.toUpper))).success
              && !(builtins.tryEval (inc.pipe (self.of (std.Value.Bound.gte 0) std.Int self.id))).success
              &&
                !(
                  builtins.tryEval (
                    (self.of std.Int (std.Int |> std.Value.join std.String) self.id).pipe inc
                  )
                ).success
              &&
                (
                  (
                    self.Typed.chain [
                      inc
                      (self.cast (std.Value.Bound.gte 0))
                      (self.of (std.Value.Bound.gte 0) std.Int (x: x * 2))
                    ]
                  ) 4 == 10
                )
              &&
                !(
                  builtins.tryEval (
                    (
                      self.Typed.chain [
                        inc
                        (self.cast (std.Value.Bound.gte 0))
                      ]
                    ) (-5)
                  )
                ).success
              && (((self.of std.String std.Never builtins.throw).pipe inc) |> std.Value.lte (self std.String std.Int))
              && (((self.of std.Int std.Any std.Int.toString).pipe (self.of std.String std.String std.String.toUpper)) 7 == "7")
            )
            |> std.test.ok;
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
      <| (
        std.Value.Parameterized (F: F std.Never std.Any) (arg: ret: std.Value.Fn arg ret)
        // {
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

          chain =
            std.doc "Pipes `x` left-to-right through a list of functions (`x |> Function.chain [ f g h ]`)."
              (fs: x: fs |> std.List.fold x (acc: f: f acc));

          fanout =
            std.doc "Applies two functions to the same input, returning `{ fst = f x; snd = g x; }`."
              (
                f: g: x: {
                  fst = f x;
                  snd = g x;
                }
              );

          split =
            std.doc "Applies `f` to `pair.fst` and `g` to `pair.snd`, returning `{ fst; snd; }`."
              (
                f: g:
                { fst, snd }:
                {
                  fst = f fst;
                  snd = g snd;
                }
              );

          on =
            std.doc "Projects both arguments of a binary function `f` through `proj` (`on f proj a b == f (proj a) (proj b)`)."
              (
                f: proj: a: b:
                f (proj a) (proj b)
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

          Typed =
            std.doc ''
              Prototype for a contract-checked, composable callable Self object (`composable-`, `__functor`, `arg`, `ret`, `raw`, `pipe`, `compose`, `chain`, `adapt`, `mapInput`, `mapOutput`).
            ''
            <| std.object (
              { self, std, ... }:
              let
                inc =
                  self
                  |> std.fork {
                    arg = std.Int;
                    ret = std.Int;
                    raw = x: x + 1;
                  };
                dbl =
                  self
                  |> std.fork {
                    arg = std.Int;
                    ret = std.Int;
                    raw = x: x * 2;
                  };
              in
              std.test.suite {
                composable- = std.test.specOf std.Composable;
                target = self;
                values = [
                  self.id
                  inc
                  dbl
                ];
                same =
                  f: g:
                  [
                    (-2)
                    0
                    3
                  ]
                  |> std.List.all (x: f x == g x);
              }
              <| {
                composable- = std.Composable;

                arg = std.Any;
                ret = std.Any;
                raw = std.Function.id;

                # Assumes `x` already satisfies `self.arg`; checks `self.ret` unless `ret == Any`.
                run =
                  if std.Value.isAny self.ret then
                    self.raw
                  else
                    x: self.raw x |> std.Value.check' self.ret;

                __functor =
                  if std.Value.isAny self.arg then
                    _: self.run
                  else
                    _: x: self.run (x |> std.Value.check' self.arg);
                __lattice__ = {
                  kind = "fn";
                  inherit (self) arg ret;
                };

                id = std.atom (
                  std.Function.Typed
                  |> std.fork {
                    arg = std.Any;
                    ret = std.Any;
                    raw = std.Function.id;
                  }
                );

                pipe =
                  next:
                  let
                    rhs = std.Function.wrap next;
                    proven = self.ret |> std.Value.lte rhs.arg;
                    invalid = !proven && !std.Value.isAny self.ret;
                  in
                  std.Function.Typed
                  |> std.fork {
                    inherit (self) arg;
                    inherit (rhs) ret;
                    raw = std.Function.pipe self.raw rhs.raw;
                    run = std.Function.pipe self.run (if proven then rhs.run else rhs);
                  }
                  |> std.kernel.throwIf invalid
                    "Function.Typed.pipe: incompatible types ${std.Value.describe self} |> ${std.Value.describe rhs}";

                adapt =
                  pre: post:
                  std.Function.Typed
                  |> std.fork {
                    arg = std.Any;
                    ret = std.Any;
                    raw = x: post (self (pre x));
                  };

                mapInput = pre: self.adapt pre std.Function.id;
                mapOutput = post: self.adapt std.Function.id post;
              }
            );

          of =
            std.doc "Wraps `raw` into a contract-checked, composable callable Self object (`std.Function.of Arg Ret raw`)."
            <| (
              arg: ret: raw:
              self.Typed
              |> std.fork {
                inherit arg ret raw;
              }
            );

          wrap =
            std.doc "Idempotently wraps any callable `raw` into a composable Self object (preserves existing `Typed` contracts)."
            <| (
              raw:
              if (raw ? run) && (raw ? raw) && (raw ? arg) && (raw ? ret) then
                raw
              else
                self.of std.Any std.Any raw
            );

          cast =
            std.doc "Explicit runtime contract cast (`Any -> schema`), for narrowing overlapping types in a `Typed` pipeline."
            <| (schema: self.of std.Any schema self.id);
        }
      )
    );
}
