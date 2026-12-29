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
        Pass = std.Value.Unit "std.test.Outcome.Pass";
        Fail = std.Value.Data "std.test.Outcome.Fail" std.String;
        Outcome = std.Value.Variant { inherit Pass Fail; };

        getTests = std.Attrs.getPath [
          "org"
          "self"
          "tests"
        ];

        collectSuite =
          prefix: node:
          if node |> std.Value.lte Outcome then
            [
              {
                name = prefix;
                outcome = node;
              }
            ]
          else if std.kernel.isEvaluated node then
            (std.reflect node).slots.all |> std.List.flatMap (k: collectSuite "${prefix}.${k}" node.${k})
          else if builtins.isAttrs node && !(node |> std.Attrs.containsKey "__tag__") then
            node |> std.Attrs.keys |> std.List.flatMap (k: collectSuite "${prefix}.${k}" node.${k})
          else
            [
              {
                name = prefix;
                outcome = Fail "expected std.test.Outcome or test group, got ${std.Value.describe (std.Value.Singleton node)}";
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
          outcomes: outcomes |> std.List.find (r: r |> std.Value.lte Fail) |> std.Option.unwrapOr Pass;
      in
      {
        inherit Pass Fail Outcome;

        suite = std.doc "Attaches a test suite to any object or slot mirror under `org.self.tests`." (
          tests: std.meta { org.self.tests = tests; }
        );

        ok = std.doc "Asserts that a boolean is `true`." (
          cond: if cond then Pass else Fail "assertion failed"
        );

        okWith = std.doc "Asserts that a boolean is `true` with a custom failure message." (
          msg: cond: if cond then Pass else Fail msg
        );

        eq = std.doc "Asserts `actual == expected` (`actual |> test.eq expected`)." (
          expected: actual:
          if actual == expected then
            Pass
          else
            Fail "expected ${std.Value.describe (std.Value.Singleton expected)}, got ${std.Value.describe (std.Value.Singleton actual)}"
        );

        ne = std.doc "Asserts `actual != unexpected` (`actual |> test.ne unexpected`)." (
          unexpected: actual:
          if actual != unexpected then
            Pass
          else
            Fail "expected value different from ${std.Value.describe (std.Value.Singleton unexpected)}"
        );

        throws = std.doc "Asserts that forcing `expr` throws an evaluation error." (
          expr: if !(builtins.tryEval expr).success then Pass else Fail "expected expression to throw"
        );

        fits = std.doc "Asserts `a ⊑ b` in the value lattice (`a |> test.fits b`)." (
          super: sub:
          if sub |> std.Value.lte super then
            Pass
          else
            Fail "expected ${std.Value.describe sub} ⊑ ${std.Value.describe super}"
        );

        notFits = std.doc "Asserts `a ⋢ b` in the value lattice (`a |> test.notFits b`)." (
          super: sub:
          if !(sub |> std.Value.lte super) then
            Pass
          else
            Fail "expected ${std.Value.describe sub} ⋢ ${std.Value.describe super}"
        );

        implements =
          std.doc
            "Asserts that object/module `obj` implements structural interface `iface` (`obj |> test.implements iface`)."
            (
              iface: obj:
              if obj |> std.Value.implements iface then
                Pass
              else
                Fail "expected ${std.Value.describe obj} to implement ${std.Value.describe iface}"
            );

        equiv = std.doc "Asserts `a ≡ b` in the value lattice (`a |> test.equiv b`)." (
          other: a:
          if a |> std.Value.eq other then
            Pass
          else
            Fail "expected ${std.Value.describe a} ≡ ${std.Value.describe other}"
        );

        forAll = std.doc "Checks predicate `pred` across every element of `xs`." (
          label: pred: xs:
          xs
          |> std.List.map (
            x:
            if pred x then Pass else Fail "${label}: failed for ${std.Value.describe (std.Value.Singleton x)}"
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
                split = entries |> std.List.partition ({ outcome, ... }: outcome |> std.Value.lte Pass);
                failures =
                  split.rest
                  |> std.List.map (
                    { name, outcome }:
                    {
                      inherit name;
                      message = outcome |> std.Value.unwrap' Fail;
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
