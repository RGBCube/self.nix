{ self, std, ... }:
std.document ''
  Unified callable value schema (`std.Function` matches raw lambdas and `__functor` objects; callable as `std.Function Arg Ret`), `Adapter`, core combinators (`id`, `const`, `flip`, `compose`, `pipe`, `chain`, `fanout`, `split`, `on`, `fix`, `adapt`, `branch*`, `applyIf*`), and composable typed function wrappers (`Typed`, `of`, `wrap`, `cast`).
''
<| std.test.suite {
  adapter- = (std.metadataOf std.Adapter).std.test.spec;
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
        ) == 7
        &&
          (self.fanout (x: x + 1) (x: x * 2) 5) == {
            fst = 6;
            snd = 10;
          }
        &&
          (self.split (x: x + 1) (x: x * 2) {
            fst = 3;
            snd = 4;
          }) == {
            fst = 4;
            snd = 8;
          }
        && (self.on (a: b: a < b) (user: user.age) { age = 20; } { age = 30; })
      )
      |> std.test.ok;
    typedFunctionComposable =
      let
        addOne = self.of std.Integer std.Integer (x: x + 1);
        double = self.of std.Integer std.Integer (x: x * 2);
        toString = self.of std.Integer std.String std.Integer.toString;
        pipeline = self.Typed.chain [
          addOne
          double
          toString
        ];
        adapted = addOne.adapt (s: s |> std.String.length) (n: n * 10);
      in
      (
        (pipeline 4 == "10")
        && (pipeline |> std.Value.lte (self std.Integer std.String))
        && (pipeline |> std.Value.lte self)
        && ((toString.compose addOne) 5 == "6")
        && (adapted "abc" == 40)
        && ((self.wrap (x: x + 1)).pipe (x: x * 3) 2 == 9)
        && ((self.wrap addOne) |> std.Value.lte (self std.Integer std.Integer))
        && !(builtins.tryEval (pipeline "bad")).success
        && !(builtins.tryEval (addOne.pipe (self.of std.String std.String std.String.toUpper))).success
        && !(builtins.tryEval (addOne.pipe (self.of (std.Value.Bound.gte 0) std.Integer self.id))).success
        && !(builtins.tryEval (
          (self.of std.Integer (std.Integer |> std.Value.join std.String) self.id).pipe addOne
        )).success
        && (
          (self.Typed.chain [
            addOne
            (self.cast (std.Value.Bound.gte 0))
            (self.of (std.Value.Bound.gte 0) std.Integer (x: x * 2))
          ])
            4 == 10
        )
        && !(builtins.tryEval (
          (self.Typed.chain [
            addOne
            (self.cast (std.Value.Bound.gte 0))
          ])
            (-5)
        )).success
        && (
          ((self.of std.String std.Never builtins.throw).pipe addOne)
          |> std.Value.lte (self std.String std.Integer)
        )
        && (
          ((self.of std.Integer std.Any std.Integer.toString).pipe (
            self.of std.String std.String std.String.toUpper
          ))
            7 == "7"
        )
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
  std.Value.Parameterized (Function: Function std.Never std.Any) (
    input: output: std.Value.Function input output
  )
  // {
    adapter- = std.Adapter;

    id = x: x;
    const = x: _: x;
    fix =
      f:
      let
        x = f x;
      in
      x;
    flip =
      f: b: a:
      f a b;
    compose =
      f: g: x:
      f (g x);

    adapt =
      pre: post: fn: x:
      post (fn (pre x));

    pipe =
      std.document
        "Left-to-right function composition (`pipe f g x == g (f x)`, dual of `Function.compose`)."
        (
          f: g: x:
          g (f x)
        );

    chain =
      std.document
        "Pipes `x` left-to-right through a list of functions (`x |> Function.chain [ f g h ]`)."
        (fs: x: fs |> std.List.fold x (acc: f: f acc));

    fanout =
      std.document "Applies two functions to the same input, returning `{ fst = f x; snd = g x; }`."
        (
          f: g: x: {
            fst = f x;
            snd = g x;
          }
        );

    split = std.document "Applies `f` to `pair.fst` and `g` to `pair.snd`, returning `{ fst; snd; }`." (
      f: g:
      { fst, snd }:
      {
        fst = f fst;
        snd = g snd;
      }
    );

    on =
      std.document
        "Projects both arguments of a binary function `f` through `project` (`on f project a b == f (project a) (project b)`)."
        (
          f: project: a: b:
          f (project a) (project b)
        );

    branch =
      std.document
        "Applies `consequence` to `x` if `cond` is true, else `alternative` (`x |> Function.branch cond consequence alternative`)."
        (
          cond: consequence: alternative: x:
          cond |> std.Bool.branch (consequence x) (alternative x)
        );

    branchBy =
      std.document
        "Applies `consequence` to `x` if `pred x` is true, else `alternative` (`x |> Function.branchBy pred consequence alternative`)."
        (
          pred: consequence: alternative: x:
          pred x |> std.Bool.branch (consequence x) (alternative x)
        );

    applyIf = std.document "Applies `f` to `x` when `cond` is true, otherwise returns `x` unchanged." (
      cond: f: self.branch cond f self.id
    );

    applyIfNot =
      std.document "Applies `f` to `x` when `cond` is false, otherwise returns `x` unchanged."
        (cond: f: self.branch cond self.id f);

    applyIfBy =
      std.document "Applies `f` to `x` when `pred x` is true, otherwise returns `x` unchanged."
        (pred: f: self.branchBy pred f self.id);

    applyIfNotBy =
      std.document "Applies `f` to `x` when `pred x` is false, otherwise returns `x` unchanged."
        (pred: f: self.branchBy pred self.id f);

    Typed =
      std.document ''
        Prototype for a contract-checked, composable callable Self object (`composable-`, `__functor`, `input`, `output`, `raw`, `pipe`, `compose`, `chain`, `adapt`, `mapInput`, `mapOutput`).
      ''
      <| std.object (
        { self, std, ... }:
        let
          addOne =
            self
            |> std.fork {
              input = std.Integer;
              output = std.Integer;
              raw = x: x + 1;
            };
          double =
            self
            |> std.fork {
              input = std.Integer;
              output = std.Integer;
              raw = x: x * 2;
            };
        in
        std.test.suite {
          composable- = (std.metadataOf std.Composable).std.test.spec;
          target = self;
          values = [
            self.id
            addOne
            double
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

          input = std.Any;
          output = std.Any;
          raw = std.Function.id;

          # Assumes `x` already satisfies `self.input`; checks `self.output` unless `output == Any`.
          run =
            if std.Value.isAny self.output then self.raw else x: self.raw x |> std.Value.check' self.output;

          __functor =
            if std.Value.isAny self.input then
              _: self.run
            else
              _: x: self.run (x |> std.Value.check' self.input);
          __lattice__ = {
            kind = "function";
            inherit (self) input output;
          };

          id = std.atom (
            std.Function.Typed
            |> std.fork {
              input = std.Any;
              output = std.Any;
              raw = std.Function.id;
            }
          );

          pipe =
            next:
            let
              right = std.Function.wrap next;
              proven = self.output |> std.Value.lte right.input;
              invalid = !proven && !std.Value.isAny self.output;
            in
            std.Function.Typed
            |> std.fork {
              inherit (self) input;
              inherit (right) output;
              raw = std.Function.pipe self.raw right.raw;
              run = std.Function.pipe self.run (if proven then right.run else right);
            }
            |> std.kernel.throwIf invalid "Function.Typed.pipe: incompatible types ${std.Value.describe self} |> ${std.Value.describe right}";

          adapt =
            pre: post:
            std.Function.Typed
            |> std.fork {
              input = std.Any;
              output = std.Any;
              raw = x: post (self (pre x));
            };

          mapInput = pre: self.adapt pre std.Function.id;
          mapOutput = post: self.adapt std.Function.id post;
        }
      );

    of =
      std.document "Wraps `raw` into a contract-checked, composable callable Self object (`std.Function.of Input Output raw`)."
      <| (
        input: output: raw:
        self.Typed
        |> std.fork {
          inherit input output raw;
        }
      );

    wrap =
      std.document "Idempotently wraps any callable `raw` into a composable Self object (preserves existing `Typed` contracts)."
      <| (
        raw:
        if (raw ? run) && (raw ? raw) && (raw ? input) && (raw ? output) then
          raw
        else
          self.of std.Any std.Any raw
      );

    cast =
      std.document "Explicit runtime contract cast (`Any -> schema`), for narrowing overlapping types in a `Typed` pipeline."
      <| (schema: self.of std.Any schema self.id);
  }
)
