{ std }:
std.document ''
  Unified callable value schema (`std.Function` matches raw lambdas and `__functor` objects; callable as `std.Function Arg Ret`), `Adapter`, core combinators (`id`, `const`, `flip`, `compose`, `pipe`, `chain`, `fanout`, `split`, `on`, `fix`, `adapt`, `branch*`, `applyIf*`), and composable typed function wrappers (`Typed`, `of`, `wrap`, `cast`).
''
<| std.object (
  self:
  std.test.suite {
    adapter- = (std.metadataOf' std.Adapter).std.test.spec;
    target = self;
    values = [
      (std.Integer.add 1)
      (std.Integer.mul 2)
    ];
    inputs = [
      (-2)
      0
      3
    ];
    pre1 = std.Integer.add 2;
    pre2 = std.Integer.mul 3;
    post1 = std.Integer.sub 1;
    post2 = std.Integer.mul 4;

    cases = {
      fitsLambda = (value: value) |> std.test.fits self;
      fitsFunctor = { __functor = _: value: value; } |> std.test.fits self;
      id = (42 |> self.id) |> std.test.eq 42;
      const = (self.const 7 "ignored") |> std.test.eq 7;
      flip = (self.flip (left: right: "${left}-${right}") "b" "a") |> std.test.eq "a-b";
      compose = (self.compose (std.Integer.mul 2) (std.Integer.add 1) 4) |> std.test.eq 10;
      pipe = (self.pipe (std.Integer.add 1) (std.Integer.mul 2) 4) |> std.test.eq 10;
      chainFanoutSplitOn =
        (
          (
            4
            |> self.chain [
              (std.Integer.add 1)
              (std.Integer.mul 2)
              (std.Integer.sub 3)
            ]
          ) == 7
          &&
            (self.fanout (std.Integer.add 1) (std.Integer.mul 2) 5) == {
              fst = 6;
              snd = 10;
            }
          &&
            (self.split (std.Integer.add 1) (std.Integer.mul 2) {
              fst = 3;
              snd = 4;
            }) == {
              fst = 4;
              snd = 8;
            }
          && (self.on (left: right: left |> std.Integer.lt right) (user: user.age) { age = 20; } {
            age = 30;
          })
        )
        |> std.test.ok;
      typedFunctionComposable =
        let
          addOne = self.of std.Integer std.Integer (std.Integer.add 1);
          double = self.of std.Integer std.Integer (std.Integer.mul 2);
          toString = self.of std.Integer std.String std.Integer.toString;
          pipeline = self.Typed.chain [
            addOne
            double
            toString
          ];
          adapted = addOne.adapt (text: text |> std.String.length) (std.Integer.mul 10);
        in
        {
          composition =
            (
              (pipeline 4 == "10")
              && (pipeline |> std.Value.lte (self std.Integer std.String))
              && (pipeline |> std.Value.lte self)
              && ((toString.compose addOne) 5 == "6")
              && (adapted "abc" == 40)
              && ((self.wrap (std.Integer.add 1)).pipe (std.Integer.mul 3) 2 == 9)
              && ((self.wrap addOne) |> std.Value.lte (self std.Integer std.Integer))
              && (
                (self.Typed.chain [
                  addOne
                  (self.cast (std.Value.Bound.gte 0))
                  (self.of (std.Value.Bound.gte 0) std.Integer (std.Integer.mul 2))
                ])
                  4 == 10
              )
              && (
                ((self.of std.String std.Never (message: throw message)).pipe addOne)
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
          badInputThrows = std.test.throws (pipeline "bad");
          incompatiblePipeThrows = std.test.throws (
            addOne.pipe (self.of std.String std.String std.String.toUpper)
          );
          narrowerInputPipeThrows = std.test.throws (
            addOne.pipe (self.of (std.Value.Bound.gte 0) std.Integer self.id)
          );
          unionOutputPipeThrows = std.test.throws (
            (self.of std.Integer (std.Integer |> std.Value.join std.String) self.id).pipe addOne
          );
          failedCastThrows = std.test.throws (
            (self.Typed.chain [
              addOne
              (self.cast (std.Value.Bound.gte 0))
            ])
              (-5)
          );
        };
      fix =
        let
          factorial = self.fix (
            recurse: num:
            if num |> std.Integer.lte 1 then 1 else num |> std.Integer.mul (recurse (num |> std.Integer.sub 1))
          );
        in
        (factorial 5) |> std.test.eq 120;
      branchAndApplyIf =
        (
          (5 |> self.branch true (std.Integer.add 1) (std.Integer.sub 1)) == 6
          && (5 |> self.branch false (std.Integer.add 1) (std.Integer.sub 1)) == 4
          && ((-3) |> self.branchBy (std.Integer.lt 0) (value: -value) self.id) == 3
          && (5 |> self.applyIf true (std.Integer.mul 2)) == 10
          && (5 |> self.applyIf false (std.Integer.mul 2)) == 5
          && (5 |> self.applyIfNot false (std.Integer.mul 2)) == 10
          && (5 |> self.applyIfNot true (std.Integer.mul 2)) == 5
          && ((-3) |> self.applyIfBy (std.Integer.lt 0) (value: -value)) == 3
          && (3 |> self.applyIfBy (std.Integer.lt 0) (value: -value)) == 3
          && (3 |> self.applyIfNotBy (std.Integer.lt 0) (std.Integer.add 1)) == 4
          && ((-3) |> self.applyIfNotBy (std.Integer.lt 0) (std.Integer.add 1)) == (-3)
        )
        |> std.test.ok;
      arguments = {
        destructuredLambda =
          (
            (
              {
                a,
                b ? 1,
              }:
              a + b
            )
            |> self.arguments
          )
          |> std.test.eq {
            a = false;
            b = true;
          };
        positionalLambda = (value: value) |> self.arguments |> std.test.eq { };
        functor =
          (
            {
              __functor =
                _:
                {
                  a,
                  b ? 1,
                }:
                a + b;
            }
            |> self.arguments
          )
          |> std.test.eq {
            a = false;
            b = true;
          };
        explicitFunctionArgs =
          (
            {
              __functor = _: arguments: arguments;
              __functionArgs = {
                x = false;
              };
            }
            |> self.arguments
          )
          |> std.test.eq {
            x = false;
          };
      };
      callWith =
        let
          fn =
            {
              a,
              b ? 10,
            }:
            a + b;
          functor = {
            __functor = _: fn;
          };
          selfScope = std.evaluate {
            base- = {
              a = 5;
            };
            extra = 99;
          };
        in
        {
          selectsAndUsesDefault =
            (
              fn
              |> self.callWith {
                a = 3;
                extra = 1;
              }
            )
            |> std.test.eq 13;
          overridesDefault =
            (
              fn
              |> self.callWith {
                a = 3;
                b = 4;
              }
            )
            |> std.test.eq 7;
          worksWithFunctor = (functor |> self.callWith { a = 2; }) |> std.test.eq 12;
          worksWithSelfObject = (fn |> self.callWith selfScope) |> std.test.eq 15;
          missingRequiredThrows = std.test.throws (fn |> self.callWith { b = 1; });
        };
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

      arguments =
        std.document
          "Returns the declared destructured argument set `{ <name> = <hasDefault>; }` of a lambda or `__functor` callable (`{ }` for positional functions)."
          (
            fn:
            if fn ? __functor then
              if fn ? __functionArgs then
                fn.__functionArgs
              else
                let
                  inner = fn.__functor fn;
                in
                if inner |> std.Value.lte self then self.arguments inner else { }
            else
              std.__builtins.functionArgs fn
          );

      callWith =
        std.document
          "Calls a destructuring function `fn` with only the arguments it declares selected from `scope` (`fn |> std.Function.callWith scope`)."
          (
            scope: fn:
            let
              arguments = self.arguments fn;
              missing =
                arguments
                |> std.Attrs.filter std.Bool.not
                |> std.Attrs.keys
                |> std.List.filter (name: !(scope |> std.Attrs.containsKey name));
            in
            fn (scope |> std.Attrs.intersect arguments)
            |>
              std.throwIf (!std.List.isEmpty missing)
                "std.Function.callWith: missing required argument(s): ${missing |> std.String.join ", "}"
          );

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
          std.test.suite {
            composable- = (std.metadataOf' std.Composable).std.test.spec;
            target = self;
            values = [
              self.id
              (std.Function.of std.Integer std.Integer (value: value + 1))
              (std.Function.of std.Integer std.Integer (std.Integer.mul 2))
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
          <| (
            std.callable (
              if std.Value.isAny self.input then
                self.run
              else
                value: self.run (value |> std.Value.check' self.input)
            )
            // {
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

              __lattice = std.atom {
                kind = "function";
                inherit (self) input output;
              };

              id = std.atom std.Function.Typed;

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
          )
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
