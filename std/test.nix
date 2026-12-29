{ std, ... }:
{
  std.test =
    std.doc ''
      In-system mirror-based test framework (`suite`, `run`, `run'`, `runAll`, assertions, and property combinators `forAll`/`forAllPairs`/`forAllTriples`).

      Tests attach to any object or slot via `std.test.suite { ... }` (stored on mirrors under `org.self.tests`),
      stay lazy until executed, and never pollute `slots.all` or runtime values.
      Algebraic class laws live locally on each class (`std.Eq.laws`, `std.Monoid.laws`, `std.Monad.laws`, ...).
    ''
    <| std.object (
      { self, std, ... }:
      let
        Pass = std.Type.Unit "std.test.Result.Pass";
        Fail = std.Type.Data "std.test.Result.Fail" std.String;
        Result = std.Type.Variant { inherit Pass Fail; };

        getTests = std.Attrs.getPath [
          "org"
          "self"
          "tests"
        ];

        collectSuite =
          prefix: node:
          if node |> std.Type.memberOf Result then
            [
              {
                name = prefix;
                result = node;
              }
            ]
          else if std.kernel.isEvaluated node then
            (std.reflect node).slots.all |> std.List.flatMap (k: collectSuite "${prefix}.${k}" node.${k})
          else if builtins.isAttrs node && !(node |> std.Attrs.containsKey "__type__") then
            node |> std.Attrs.keys |> std.List.flatMap (k: collectSuite "${prefix}.${k}" node.${k})
          else
            [
              {
                name = prefix;
                result = Fail "expected std.test.Result or test group, got ${std.Type.describe (std.Type.Singleton node)}";
              }
            ];

        collectObject =
          obj:
          let
            m = std.reflect obj;
            path = std.pathOf obj;
            ownTests =
              getTests m.meta |> std.Option.mapOr std.List.empty (suite: collectSuite "${path}:" suite);
            slotTests =
              m.slots.meta
              |> std.Attrs.entries
              |> std.List.flatMap (
                { name, value }:
                getTests value |> std.Option.mapOr std.List.empty (suite: collectSuite "${path}.${name}:" suite)
              );
            childTests = m.slots.children |> std.Attrs.values |> std.List.flatMap collectObject;
          in
          ownTests ++ slotTests ++ childTests;

        firstFailure =
          results: results |> std.List.find (r: r |> std.Type.memberOf Fail) |> std.Option.unwrapOr Pass;
      in
      {
        inherit Pass Fail Result;

        suite = std.doc "Attaches a test suite to any object or slot mirror under `org.self.tests`." (
          tests: std.meta { org.self.tests = tests; }
        );

        ok = std.doc "Asserts that a boolean is `true`." (
          cond: if cond then Pass else Fail "assertion failed"
        );

        check = std.doc "Asserts that a boolean is `true` with a custom failure message." (
          msg: cond: if cond then Pass else Fail msg
        );

        eq = std.doc "Asserts `actual == expected` (`actual |> test.eq expected`)." (
          expected: actual:
          if actual == expected then
            Pass
          else
            Fail "expected ${std.Type.describe (std.Type.Singleton expected)}, got ${std.Type.describe (std.Type.Singleton actual)}"
        );

        ne = std.doc "Asserts `actual != unexpected` (`actual |> test.ne unexpected`)." (
          unexpected: actual:
          if actual != unexpected then
            Pass
          else
            Fail "expected value different from ${std.Type.describe (std.Type.Singleton unexpected)}"
        );

        throws = std.doc "Asserts that forcing `expr` throws an evaluation error." (
          expr: if !(builtins.tryEval expr).success then Pass else Fail "expected expression to throw"
        );

        subtypes = std.doc "Asserts `a ⊑ b` (`a |> test.subtypes b`)." (
          super: sub:
          if sub |> std.Type.subtypes super then
            Pass
          else
            Fail "expected ${std.Type.describe sub} ⊑ ${std.Type.describe super}"
        );

        implements =
          std.doc
            "Asserts that object/module `obj` implements structural interface `iface` (`obj |> test.implements iface`)."
            (
              iface: obj:
              if obj |> std.Type.implements iface then
                Pass
              else
                Fail "expected ${std.Type.describe obj} to implement ${std.Type.describe iface}"
            );

        notSubtypes = std.doc "Asserts `a ⋢ b` (`a |> test.notSubtypes b`)." (
          super: sub:
          if !(sub |> std.Type.subtypes super) then
            Pass
          else
            Fail "expected ${std.Type.describe sub} ⋢ ${std.Type.describe super}"
        );

        equiv = std.doc "Asserts `a ≡ b` in the type lattice (`a |> test.equiv b`)." (
          other: a:
          if a |> std.Type.equals other then
            Pass
          else
            Fail "expected ${std.Type.describe a} ≡ ${std.Type.describe other}"
        );

        forAll = std.doc "Checks predicate `pred` across every element of `xs`." (
          label: pred: xs:
          xs
          |> std.List.map (
            x: if pred x then Pass else Fail "${label}: failed for ${std.Type.describe (std.Type.Singleton x)}"
          )
          |> firstFailure
        );

        forAllPairs = std.doc "Checks binary predicate `pred a b` across all pairs in `xs × xs`." (
          label: pred: xs:
          xs
          |> std.List.flatMap (
            a:
            xs
            |> std.List.map (b: {
              inherit a b;
            })
          )
          |> self.forAll label ({ a, b }: pred a b)
        );

        forAllTriples =
          std.doc "Checks ternary predicate `pred a b c` across all triples in `xs × xs × xs`."
            (
              label: pred: xs:
              xs
              |> std.List.flatMap (
                a:
                xs
                |> std.List.flatMap (
                  b:
                  xs
                  |> std.List.map (c: {
                    inherit a b c;
                  })
                )
              )
              |> self.forAll label (
                {
                  a,
                  b,
                  c,
                }:
                pred a b c
              )
            );

        run =
          std.doc
            "Runs all mirror-attached tests under `node`, returning `{ ok; passed; failed; failures; }`."
            (
              node:
              let
                entries = collectObject node;
                split = entries |> std.List.partition ({ result, ... }: result |> std.Type.memberOf Pass);
                failures =
                  split.rest
                  |> std.List.map (
                    { name, result }:
                    {
                      inherit name;
                      message = result |> std.Type.unwrap' Fail;
                    }
                  );
              in
              {
                ok = std.List.isEmpty failures;
                passed = std.List.length split.matched;
                failed = std.List.length failures;
                inherit failures;
              }
            );

        run' = std.doc "Like `std.test.run`, but throws a formatted error if any test fails." (
          node:
          let
            report = self.run node;
          in
          if report.ok then
            report
          else
            throw (
              "FAIL (${toString report.failed} failed, ${toString report.passed} passed):\n"
              + (
                report.failures
                |> std.List.map ({ name, message }: "  - ${name}: ${message}")
                |> std.String.join "\n"
              )
            )
        );

        runAll =
          std.doc "Runs all mirror-attached tests in `std.lobby`." <| std.boundary (self.run std.lobby);
        runAll' =
          std.doc "Runs all mirror-attached tests in `std.lobby`, throwing on any failure."
          <| std.boundary (self.run' std.lobby);
      }
    );
}
