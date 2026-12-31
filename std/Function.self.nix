{ std }:
std.document ''
  Unified callable value contract (`std.Function` matches raw lambdas and `__functor` objects; callable as `std.Function Input Output`), `Adapter`, core combinators (`id`, `const`, `flip`, `compose`, `pipe`, `chain`, `fanout`, `fanoutAll`, `on`, `fix`, `adapt`, `branch*`, `applyIf*`, `Pipe` Reducible), and composable contract-checked function wrappers (`Contract`, `wrap`, `cast`).
''
<| std.define (
  self:
  std.test {
    adapter- = std.test.of' std.Adapter;
    describable- = std.test.of' std.Describable;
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
      describePositional = (value: value) |> self.describe |> std.test.eq "<function>";
      describeStructured =
        (
          {
            alpha,
            beta ? 1,
          }:
          alpha + beta
        )
        |> self.describe
        |> std.test.eq "<function { alpha, beta? }>";
      describeCallable = std.callable (value: value) |> self.describe |> std.test.eq "<function>";
      id = 42 |> self.id |> std.test.eq 42;
      const = self.const 7 "ignored" |> std.test.eq 7;
      flip = self.flip (left: right: "${left}-${right}") "b" "a" |> std.test.eq "a-b";
      compose = self.compose (std.Integer.mul 2) (std.Integer.add 1) 4 |> std.test.eq 10;
      pipe = self.pipe (std.Integer.add 1) (std.Integer.mul 2) 4 |> std.test.eq 10;
      chainFanoutOn =
        (
          4
          |> self.chain [
            (std.Integer.add 1)
            (std.Integer.mul 2)
            (std.Integer.sub 3)
          ]
        ) == 7
        &&
          self.fanout (std.Integer.add 1) (std.Integer.mul 2) 5 == {
            _0 = 6;
            _1 = 10;
          }
        &&
          (
            5
            |> self.fanoutAll [
              (std.Integer.add 1)
              (std.Integer.mul 2)
              (std.Integer.sub 3)
            ]
          ) == {
            _0 = 6;
            _1 = 10;
            _2 = 2;
          }
        &&
          (
            4
            |> self.Pipe.concat [
              (std.Integer.add 1)
              (std.Integer.mul 2)
            ]
          ) == 10
        && self.on (left: right: left |> std.Integer.lt right) (user: user.age) { age = 20; } {
          age = 30;
        }
        |> std.test.ok;
      contractComposable =
        let
          addOne = self.Contract std.Integer std.Integer (std.Integer.add 1);
          double = self.Contract std.Integer std.Integer (std.Integer.mul 2);
          display = self.Contract std.Integer std.String std.Integer.display;
          pipeline = self.Contract.chain [
            addOne
            double
            display
          ];
          adapted = addOne.adapt (text: text |> std.String.length) (std.Integer.mul 10);
        in
        {
          composition =
            pipeline 4 == "10"
            && (pipeline |> std.Contract.lte (self std.Integer std.String))
            && (pipeline |> std.Contract.lte self)
            && display.compose addOne 5 == "6"
            && adapted "abc" == 40
            && (self.wrap (std.Integer.add 1)).pipe (std.Integer.mul 3) 2 == 9
            && (self.wrap addOne |> std.Contract.lte (self std.Integer std.Integer))
            &&
              self.Contract.chain [
                addOne
                (self.cast (std.Contract.Bound.gte 0))
                (self.Contract (std.Contract.Bound.gte 0) std.Integer (std.Integer.mul 2))
              ] 4 == 10
            && ((self.Contract std.String std.Never throw).pipe addOne |> std.Contract.lte (self std.String std.Integer))
            &&
              (self.Contract std.Integer std.Any std.Integer.display).pipe (self.Contract std.String std.String
                std.String.toUpper
              ) 7 == "7"
            |> std.test.ok;
          badInputThrows = pipeline "bad" |> std.test.throws;
          incompatiblePipeThrows =
            addOne.pipe (self.Contract std.String std.String std.String.toUpper) |> std.test.throws;
          narrowerInputPipeThrows =
            addOne.pipe (self.Contract (std.Contract.Bound.gte 0) std.Integer self.id) |> std.test.throws;
          unionOutputPipeThrows =
            (self.Contract std.Integer (std.Integer |> std.Contract.join std.String) self.id).pipe addOne
            |> std.test.throws;
          failedCastThrows =
            self.Contract.chain [
              addOne
              (self.cast (std.Contract.Bound.gte 0))
            ] (-5)
            |> std.test.throws;
        };
      fix =
        let
          factorial = self.fix (
            recurse: num:
            num
            |> std.Integer.lte 1
            |> std.Bool.branch 1 (num |> std.Integer.mul (recurse (num |> std.Integer.sub 1)))
          );
        in
        factorial 5 |> std.test.eq 120;
      branchAndApplyIf =
        (5 |> self.branch true (std.Integer.add 1) (std.Integer.sub 1)) == 6
        && (5 |> self.branch false (std.Integer.add 1) (std.Integer.sub 1)) == 4
        && (-3 |> self.branchBy (std.Integer.lt 0) (value: -value) self.id) == 3
        && (5 |> self.applyIf true (std.Integer.mul 2)) == 10
        && (5 |> self.applyIf false (std.Integer.mul 2)) == 5
        && (5 |> self.applyIfNot false (std.Integer.mul 2)) == 10
        && (5 |> self.applyIfNot true (std.Integer.mul 2)) == 5
        && (-3 |> self.applyIfBy (std.Integer.lt 0) (value: -value)) == 3
        && (3 |> self.applyIfBy (std.Integer.lt 0) (value: -value)) == 3
        && (3 |> self.applyIfNotBy (std.Integer.lt 0) (std.Integer.add 1)) == 4
        && (-3 |> self.applyIfNotBy (std.Integer.lt 0) (std.Integer.add 1)) == -3
        |> std.test.ok;
      arguments = {
        destructuredLambda =
          (
            {
              a,
              b ? 1,
            }:
            a + b
          )
          |> self.arguments
          |> std.test.eq {
            a.required = true;
            b.required = false;
          };
        positionalLambda = (value: value) |> self.arguments |> std.test.eq { };
        functor =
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
          |> std.test.eq {
            a.required = true;
            b.required = false;
          };
        explicitFunctionArgs =
          {
            __functor = _: arguments: arguments;
            __functionArgs = {
              x = false;
            };
          }
          |> self.arguments
          |> std.test.eq {
            x.required = true;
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
          selfScope = std.object {
            base- = {
              a = 5;
            };
            extra = 99;
          };
        in
        {
          selectsAndUsesDefault =
            fn
            |> self.callWith {
              a = 3;
              extra = 1;
            }
            |> std.test.eq 13;
          overridesDefault =
            fn
            |> self.callWith {
              a = 3;
              b = 4;
            }
            |> std.test.eq 7;
          worksWithFunctor = functor |> self.callWith { a = 2; } |> std.test.eq 12;
          worksWithSelfObject = fn |> self.callWith selfScope |> std.test.eq 15;
          missingRequiredThrows = fn |> self.callWith { b = 1; } |> std.test.throws;
        };
    };
  }
  <|
    std.Contract.Parameterized (Function: Function std.Never std.Any) (
      input: output: std.Contract.Function input output
    )
    // {
      adapter- = std.Adapter;
      describable- = std.Describable;

      id = value: value;
      const = value: _: value;
      fix =
        std.alias [ "fixPoint" ]
        <| (
          fn:
          let
            fixed = fn fixed;
          in
          fixed
        );
      flip =
        fn: right: left:
        fn left right;
      compose =
        outer: inner: value:
        outer (inner value);

      arguments =
        std.document
          "Returns the declared destructured argument set `{ <name> = { required = <Bool>; }; }` of a lambda or `__functor` callable (`{ }` for positional functions)."
        <| std.alias [ "functionArgs" ]
        <| (
          fn:
          fn
          |> std.callable.argumentsOf
          |> std.Option.unwrapOr (
            std.__builtins.functionArgs fn |> std.Attrs.map (hasDefault: { required = !hasDefault; })
          )
        );

      describe =
        std.document
          "Formats a lambda or `__functor` callable as `<function>` or `<function { arg, opt? }>`."
          (
            fn:
            let
              arguments = self.arguments fn;
            in
            std.Attrs.isEmpty arguments
            |> std.Bool.branch "<function>" "<function { ${
              arguments
              |> std.Attrs.entries
              |> std.List.map ({ name, value }: "${name}${!value.required |> std.Bool.thenString "?"}")
              |> std.String.join ", "
            } }>"
          );

      callWith =
        std.document
          "Calls a destructuring function `fn` with only the arguments it declares selected from `scope` (`fn |> std.Function.callWith scope`)."
        <| std.alias [ "callPackage" ]
        <| (
          scope: fn:
          let
            arguments = self.arguments fn;
            missing =
              arguments
              |> std.Attrs.filter ({ required, ... }: required)
              |> std.Attrs.difference scope
              |> std.Attrs.keys;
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
          "Applies two functions to the same input, returning `{ _0 = left value; _1 = right value; }`."
          (
            left: right: value: {
              _0 = left value;
              _1 = right value;
            }
          );

      fanoutAll =
        std.document
          "Applies a list of functions to the same input, returning an N-tuple `{ _0; _1; ...; }`."
          (fns: value: fns |> std.List.map (fn: fn value) |> std.Tuple.fromList);

      Pipe =
        std.document "Endomorphism `Reducible` view of functions (`empty = id`, `left |> combine right == pipe left right`)."
        <| std.alias [ "Endo" ]
        <| {
          reducible- = std.Reducible;
          empty = self.id;
          combine = second: first: self.pipe first second;
        };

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

      Contract =
        std.document ''
          Contract-checked, composable callable Self object (`std.Function.Contract Input Output raw`, `composable-`, `prototype-`, `id`, `pipe`, `compose`, `chain`, `adapt`, `mapInput`, `mapOutput`).
        ''
        <| std.alias [ "Typed" ]
        <| std.define (
          contractSelf:
          std.test {
            composable- = std.test.of' std.Composable;
            target = contractSelf;
            values = [
              contractSelf.id
              (contractSelf std.Integer std.Integer (value: value + 1))
              (contractSelf std.Integer std.Integer (std.Integer.mul 2))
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
          <|
            std.callable (
              input: output: raw:
              std.object {
                functionContract- = contractSelf.prototype-;
                inherit input output raw;
              }
            )
            // {
              prototype- = std.define (
                instance:
                std.callable (
                  instance.input == std.Any
                  |> std.Bool.branch instance.run (
                    value: instance.run (value |> std.Contract.check' instance.input)
                  )
                )
                // {
                  composable- = std.Composable;
                  contract- = std.Contract.Function instance.input instance.output;

                  input = std.Any;
                  output = std.Any;
                  raw = std.Function.id;

                  # Assumes `value` already satisfies `instance.input`; checks `instance.output` unless `output == Any`.
                  run =
                    instance.output == std.Any
                    |> std.Bool.branch instance.raw (
                      value: instance.raw value |> std.Contract.check' instance.output
                    );

                  id = std.atom contractSelf.id;

                  pipe =
                    next:
                    let
                      right = std.Function.wrap next;
                      proven = instance.output |> std.Contract.lte right.input;
                      invalid = !proven && instance.output != std.Any;
                    in
                    std.object {
                      functionContract- = contractSelf.prototype-;
                      inherit (instance) input;
                      inherit (right) output;
                      raw = std.Function.pipe instance.raw right.raw;
                      run = std.Function.pipe instance.run (proven |> std.Bool.branch right.run right);
                    }
                    |> std.throwIf invalid "std.Function.Contract.pipe: incompatible contracts ${std.Contract.describe instance} |> ${std.Contract.describe right}";

                  adapt =
                    pre: post:
                    std.object {
                      functionContract- = contractSelf.prototype-;
                      input = std.Any;
                      output = std.Any;
                      raw = value: post (instance (pre value));
                    };

                  mapInput = pre: instance.adapt pre std.Function.id;
                  mapOutput = post: instance.adapt std.Function.id post;
                }
              );

              id = std.atom (std.object { functionContract- = contractSelf.prototype-; });
            }
        );

      wrap =
        std.document "Idempotently wraps any callable `raw` into a composable contract-checked Self object (preserves existing `Contract` wrappers)."
        <| self.applyIfNotBy (raw: raw ? run && raw ? raw && raw ? input && raw ? output) (
          self.Contract std.Any std.Any
        );

      cast =
        std.document "Explicit runtime contract cast (`Any -> targetContract`), for narrowing overlapping contracts in a `Contract` pipeline."
        <| (targetContract: self.Contract std.Any targetContract self.id);
    }
)
