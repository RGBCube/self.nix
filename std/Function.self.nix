{ std }:
std.document ''
  Unified callable value schema (`std.Function` matches raw lambdas and `__functor` objects; callable as `std.Function Arg Ret`), `Adapter`, core combinators (`id`, `const`, `flip`, `compose`, `pipe`, `chain`, `fanout`, `split`, `on`, `fix`, `adapt`, `branch*`, `applyIf*`), and composable typed function wrappers (`Typed`, `of`, `wrap`, `cast`).
''
<| std.object (
  self:
  let
    identityTyped = std.evaluate {
      typed- = self.Typed;
      input = std.Any;
      output = std.Any;
      raw = self.id;
    };
  in
  std.test.suite {
    adapter- = (std.metadataOf std.Adapter).std.test.spec;
    target = self;
    values = [
      (value: value + 1)
      (value: value * 2)
    ];
    inputs = [
      (-2)
      0
      3
    ];
    pre1 = value: value + 2;
    pre2 = value: value * 3;
    post1 = value: value - 1;
    post2 = value: value * 4;

    cases = {
      fitsLambda = (value: value) |> std.test.fits self;
      fitsFunctor = { __functor = _: value: value; } |> std.test.fits self;
      id = (42 |> self.id) |> std.test.eq 42;
      const = (self.const 7 "ignored") |> std.test.eq 7;
      flip = (self.flip (left: right: "${left}-${right}") "b" "a") |> std.test.eq "a-b";
      compose = (self.compose (value: value * 2) (value: value + 1) 4) |> std.test.eq 10;
      pipe = (self.pipe (value: value + 1) (value: value * 2) 4) |> std.test.eq 10;
      chainFanoutSplitOn =
        (
          (
            4
            |> self.chain [
              (value: value + 1)
              (value: value * 2)
              (value: value - 3)
            ]
          ) == 7
          &&
            (self.fanout (value: value + 1) (value: value * 2) 5) == {
              fst = 6;
              snd = 10;
            }
          &&
            (self.split (value: value + 1) (value: value * 2) {
              fst = 3;
              snd = 4;
            }) == {
              fst = 4;
              snd = 8;
            }
          && (self.on (left: right: left < right) (user: user.age) { age = 20; } { age = 30; })
        )
        |> std.test.ok;
      typedFunctionComposable =
        let
          addOne = self.of std.Integer std.Integer (value: value + 1);
          double = self.of std.Integer std.Integer (value: value * 2);
          toString = self.of std.Integer std.String std.Integer.toString;
          pipeline = self.Typed.chain [
            addOne
            double
            toString
          ];
          adapted = addOne.adapt (text: text |> std.String.length) (num: num * 10);
        in
        (
          (pipeline 4 == "10")
          && (pipeline |> std.Value.lte (self std.Integer std.String))
          && (pipeline |> std.Value.lte self)
          && ((toString.compose addOne) 5 == "6")
          && (adapted "abc" == 40)
          && ((self.wrap (value: value + 1)).pipe (value: value * 3) 2 == 9)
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
              (self.of (std.Value.Bound.gte 0) std.Integer (value: value * 2))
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
          factorial = self.fix (recurse: num: if num <= 1 then 1 else num * recurse (num - 1));
        in
        (factorial 5) |> std.test.eq 120;
      branchAndApplyIf =
        (
          (5 |> self.branch true (value: value + 1) (value: value - 1)) == 6
          && (5 |> self.branch false (value: value + 1) (value: value - 1)) == 4
          && ((-3) |> self.branchBy (value: value < 0) (value: -value) self.id) == 3
          && (5 |> self.applyIf true (value: value * 2)) == 10
          && (5 |> self.applyIf false (value: value * 2)) == 5
          && (5 |> self.applyIfNot false (value: value * 2)) == 10
          && (5 |> self.applyIfNot true (value: value * 2)) == 5
          && ((-3) |> self.applyIfBy (value: value < 0) (value: -value)) == 3
          && (3 |> self.applyIfBy (value: value < 0) (value: -value)) == 3
          && (3 |> self.applyIfNotBy (value: value < 0) (value: value + 1)) == 4
          && ((-3) |> self.applyIfNotBy (value: value < 0) (value: value + 1)) == (-3)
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

      id = value: value;
      const = value: _: value;
      fix =
        fn:
        let
          fixed = fn fixed;
        in
        fixed;
      flip =
        fn: right: left:
        fn left right;
      compose =
        outer: inner: value:
        outer (inner value);

      adapt =
        pre: post: fn: value:
        post (fn (pre value));

      pipe =
        std.document
          "Left-to-right function composition (`pipe first second value == second (first value)`, dual of `std.Function.compose`)."
          (
            first: second: value:
            second (first value)
          );

      chain =
        std.document
          "Pipes `value` left-to-right through a list of functions (`value |> std.Function.chain [ fn1 fn2 fn3 ]`)."
          (fns: value: fns |> std.List.fold value (acc: fn: fn acc));

      fanout =
        std.document
          "Applies two functions to the same input, returning `{ fst = left value; snd = right value; }`."
          (
            left: right: value: {
              fst = left value;
              snd = right value;
            }
          );

      split =
        std.document "Applies `left` to `pair.fst` and `right` to `pair.snd`, returning `{ fst; snd; }`."
          (
            left: right:
            { fst, snd }:
            {
              fst = left fst;
              snd = right snd;
            }
          );

      on =
        std.document
          "Projects both arguments of a binary function `fn` through `project` (`on fn project left right == fn (project left) (project right)`)."
          (
            fn: project: left: right:
            fn (project left) (project right)
          );

      branch =
        std.document
          "Applies `consequence` to `value` if `cond` is true, else `alternative` (`value |> std.Function.branch cond consequence alternative`)."
          (
            cond: consequence: alternative: value:
            cond |> std.Bool.branch (consequence value) (alternative value)
          );

      branchBy =
        std.document
          "Applies `consequence` to `value` if `pred value` is true, else `alternative` (`value |> std.Function.branchBy pred consequence alternative`)."
          (
            pred: consequence: alternative: value:
            pred value |> std.Bool.branch (consequence value) (alternative value)
          );

      applyIf =
        std.document "Applies `fn` to `value` when `cond` is true, otherwise returns `value` unchanged."
          (cond: fn: self.branch cond fn self.id);

      applyIfNot =
        std.document "Applies `fn` to `value` when `cond` is false, otherwise returns `value` unchanged."
          (cond: fn: self.branch cond self.id fn);

      applyIfBy =
        std.document
          "Applies `fn` to `value` when `pred value` is true, otherwise returns `value` unchanged."
          (pred: fn: self.branchBy pred fn self.id);

      applyIfNotBy =
        std.document
          "Applies `fn` to `value` when `pred value` is false, otherwise returns `value` unchanged."
          (pred: fn: self.branchBy pred self.id fn);

      Typed =
        std.document ''
          Prototype for a contract-checked, composable callable Self object (`composable-`, `__functor`, `input`, `output`, `raw`, `pipe`, `compose`, `chain`, `adapt`, `mapInput`, `mapOutput`).
        ''
        <| std.object (
          self:
          let
            addOne = std.evaluate {
              typed- = self;
              input = std.Integer;
              output = std.Integer;
              raw = value: value + 1;
            };
            double = std.evaluate {
              typed- = self;
              input = std.Integer;
              output = std.Integer;
              raw = value: value * 2;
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
              left: right:
              [
                (-2)
                0
                3
              ]
              |> std.List.all (value: left value == right value);
          }
          <| {
            composable- = std.Composable;

            input = std.Any;
            output = std.Any;
            raw = std.Function.id;

            # Assumes `value` already satisfies `self.input`; checks `self.output` unless `output == Any`.
            run =
              if std.Value.isAny self.output then
                self.raw
              else
                value: self.raw value |> std.Value.check' self.output;

            __functor =
              if std.Value.isAny self.input then
                _: self.run
              else
                _: value: self.run (value |> std.Value.check' self.input);
            __lattice__ = {
              kind = "function";
              inherit (self) input output;
            };

            id = std.atom identityTyped;

            pipe =
              next:
              let
                right = std.Function.wrap next;
                proven = self.output |> std.Value.lte right.input;
                invalid = !proven && !std.Value.isAny self.output;
              in
              std.evaluate {
                typed- = std.Function.Typed;
                inherit (self) input;
                inherit (right) output;
                raw = std.Function.pipe self.raw right.raw;
                run = std.Function.pipe self.run (if proven then right.run else right);
              }
              |> std.throwIf invalid "std.Function.Typed.pipe: incompatible types ${std.Value.describe self} |> ${std.Value.describe right}";

            adapt =
              pre: post:
              std.evaluate {
                typed- = std.Function.Typed;
                input = std.Any;
                output = std.Any;
                raw = value: post (self (pre value));
              };

            mapInput = pre: self.adapt pre std.Function.id;
            mapOutput = post: self.adapt std.Function.id post;
          }
        );

      of =
        std.document "Wraps `raw` into a contract-checked, composable callable Self object (`std.Function.of Input Output raw`)."
        <| (
          input: output: raw:
          std.evaluate {
            typed- = self.Typed;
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
)
