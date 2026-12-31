{ std, org }:
std.document ''
  In-system metadata-based test framework (`Outcome`, `suite`, `Spec`, `spec`, `run`, `run'`, assertions, and quantifiers).

  Tests attach to any object or slot via `std.test.suite { ... }` (stored in metadata under `std.test.suite`),
  stay lazy until executed, and never pollute `std.Attrs.keys` or runtime values.
  Reusable trait test prototypes are plain Self objects attached via `std.test.spec`,
  retrieved via `std.test.spec.of'` and composed via normal `parent-` inheritance.
''
<| std.define (
  self:
  let
    collectSuite =
      prefix: keys: node:
      let
        name = std.List.isEmpty keys |> std.Bool.branch prefix "${prefix}:${keys |> std.String.join "."}";
      in
      std.Option.anyOf [
        (
          node
          |> std.Value.lte self.Outcome
          |> std.Bool.thenSome [
            {
              inherit name;
              outcome = node;
            }
          ]
        )
        (node |> std.Attrs.containsKey "cases" |> std.Bool.thenSome (collectSuite prefix keys node.cases))
        (
          node
          |> std.Value.lte std.Attrs
          |> std.Bool.thenSome (
            node |> std.Attrs.keys |> std.List.flatMap (key: collectSuite prefix (keys ++ [ key ]) node.${key})
          )
        )
      ]
      |> std.Option.unwrapOr [
        {
          inherit name;
          outcome = self.Outcome.Fail "expected std.test.Outcome or test group, got ${std.Value.describe node}";
        }
      ]
      |> org.nixos.nix.eval.addErrorContext "while evaluating test '${name}'";

    collectObject =
      relativePath: object:
      let
        getTests =
          metadata:
          metadata
          |> std.Attrs.getPath [
            "std"
            "test"
            "suite"
          ];
        metadata = std.metadata.of' object;
        slotEntries = metadata.std.object.slots |> std.Attrs.entries;
        ownTests =
          getTests metadata
          |> std.Option.mapOr std.List.empty (collectSuite (std.Path.display relativePath) std.List.empty);
        slotTests =
          slotEntries
          |> std.List.flatMap (
            { name, value }:
            value
            |> std.Attrs.get "metadata"
            |> std.Option.flatMap getTests
            |> std.Option.mapOr std.List.empty (
              collectSuite (std.Path.display (relativePath ++ [ name ])) std.List.empty
            )
          );
        childTests =
          slotEntries
          |> std.List.flatMap (
            { name, value }:
            value.child or false |> std.Bool.thenList (collectObject (relativePath ++ [ name ]) object.${name})
          );
      in
      ownTests ++ slotTests ++ childTests;
  in
  std.metadata {
    std.test.suite = {
      outcomeVariant = {
        passFits = self.Outcome.Pass |> self.fits self.Outcome;
        failFits = self.Outcome.Fail "oops" |> self.fits self.Outcome;
        matchPass =
          self.Outcome.Pass
          |> self.Outcome.match {
            Pass = std.Function.const "ok";
            Fail = std.Function.id;
          }
          |> self.eq "ok";
        matchFail =
          self.Outcome.Fail "oops"
          |> self.Outcome.match {
            Pass = std.Function.const "ok";
            Fail = std.Function.id;
          }
          |> self.eq "oops";
      };
      assertions = {
        okPass = true |> self.ok |> self.eq self.Outcome.Pass;
        okFail = false |> self.ok |> self.fits self.Outcome.Fail;
        notOkPass = false |> self.notOk |> self.eq self.Outcome.Pass;
        notOkFail = true |> self.notOk |> self.fits self.Outcome.Fail;
        okWithMsg = false |> self.okWith "boom" |> self.eq (self.Outcome.Fail "boom");
        eqNe = (1 |> self.eq 1) == self.Outcome.Pass && (1 |> self.ne 2) == self.Outcome.Pass |> self.ok;
        throwsNotThrows =
          self.throws (throw "boom") == self.Outcome.Pass
          && self.notThrows 42 == self.Outcome.Pass
          && (self.notThrows (throw "boom") |> std.Value.lte self.Outcome.Fail)
          |> self.ok;
        fitsNotFits =
          (1 |> self.fits std.Integer) == self.Outcome.Pass
          && ("a" |> self.notFits std.Integer) == self.Outcome.Pass
          |> self.ok;
        equivNotEquiv =
          (std.Integer |> self.equiv std.Integer) == self.Outcome.Pass
          && (std.Integer |> self.notEquiv std.String) == self.Outcome.Pass
          |> self.ok;
        implementsNotImplements =
          (std.Integer.Sum |> self.implements std.Reducible) == self.Outcome.Pass
          && ({ } |> self.notImplements std.Reducible) == self.Outcome.Pass
          |> self.ok;
        forAllShortCircuits =
          [
            1
            2
            3
          ]
          |> self.forAll "lt2" (std.Integer.lt 2)
          |> self.eq (self.Outcome.Fail "lt2: failed for 2");
      };
      runnerReportsFailure =
        let
          sample = std.object {
            probe =
              self.suite {
                good = true |> self.ok;
                bad = false |> self.okWith "nope";
              }
              <| { };
          };
          report = self.run sample;
          localReport = self.run sample.probe;
        in
        !report.ok
        && report.passed == 1
        && report.failed == 1
        &&
          std.List.head' report.failures == {
            name = "$.probe:bad";
            message = "nope";
          }
        && (std.List.head' localReport.failures).name == "$:bad"
        |> self.ok;
      runThrowsOnFailure = self.throws (
        self.run' (std.object { probe = self.suite { bad = false |> self.ok; } <| { }; }).probe
      );
      specAndSuiteAccessors =
        (std.Reducible |> self.spec.of |> std.Value.lte std.Option.Some)
        && (42 |> self.spec.of) == std.Option.None
        && (std.object { } |> self.spec.of) == std.Option.None
        && (std.Bool |> self.suite.of |> std.Value.lte std.Option.Some)
        && (42 |> self.suite.of) == std.Option.None
        |> self.ok;
      specOfBangThrowsWhenMissing = self.throws (std.object { } |> self.spec.of');
    };
  }
  <| {
    Outcome =
      std.document "Result of a single test assertion (`Pass` or `Fail <message>`)."
      <| std.define (self: {
        variant- = std.Value.Variant { inherit (self) Pass Fail; };
        Pass = std.Value.Unit "std.test.Outcome.Pass";
        Fail = std.Value.Data "std.test.Outcome.Fail" std.String;
      });

    suite =
      std.document "Attaches a test suite to any object or slot metadata under `std.test.suite`; provides `of`."
      <| (
        std.callable (tests: std.metadata { std.test.suite = tests; })
        // {
          of =
            std.document
              "Reads the `std.test.suite` attached to `object` (`Option Attrs`, `None` for non-objects or objects without a suite)."
              (
                object:
                object
                |> std.metadata.of
                |> std.Option.flatMap (
                  std.Attrs.getPath [
                    "std"
                    "test"
                    "suite"
                  ]
                )
              );
        }
      );

    Spec =
      std.document "Base prototype for reusable Self test specifications (`target`, `values`)."
      <| {
        target = std.Value.abstract std.Any;
        values = std.Value.abstract std.List;
      };

    spec =
      std.document
        "Attaches a reusable Self test specification prototype to an object's metadata under `std.test.spec`; provides `of` and `of'`."
        (
          std.callable (spec: std.metadata { std.test.spec = spec; })
          // {
            of =
              std.document
                "Reads the `std.test.spec` prototype attached to `object` (`Option Object`, `None` for non-objects or objects without a spec)."
                (
                  object:
                  object
                  |> std.metadata.of
                  |> std.Option.flatMap (
                    std.Attrs.getPath [
                      "std"
                      "test"
                      "spec"
                    ]
                  )
                );
            of' =
              std.document
                "Reads the `std.test.spec` prototype attached to `object`, throwing if none is attached."
                (
                  object:
                  object
                  |> self.spec.of
                  |> std.Option.expect' "std.test.spec.of': expected an object with a test spec"
                );
          }
        );

    okWith = std.document "Asserts that a bool is `true` with a custom failure message." (
      message: std.Bool.branch self.Outcome.Pass (self.Outcome.Fail message)
    );

    ok = std.document "Asserts that a bool is `true`." (self.okWith "assertion failed");
    notOk = std.document "Asserts that a bool is `false`." (
      cond: !cond |> self.okWith "expected false, got true"
    );

    eq = std.document "Asserts `actual == expected` (`actual |> test.eq expected`)." (
      expected: actual:
      actual == expected
      |> self.okWith "expected ${std.Value.describe expected}, got ${std.Value.describe actual}"
    );

    ne = std.document "Asserts `actual != unexpected` (`actual |> test.ne unexpected`)." (
      unexpected: actual:
      actual != unexpected |> self.okWith "expected value different from ${std.Value.describe unexpected}"
    );

    throws = std.document "Asserts that forcing `expression` throws an evaluation error." (
      expression:
      expression
      |> org.nixos.nix.eval.try
      |> std.Value.lte std.Option.None
      |> self.okWith "expected expression to throw"
    );

    notThrows = std.document "Asserts that forcing `expression` succeeds without throwing." (
      expression:
      expression
      |> org.nixos.nix.eval.try
      |> std.Value.lte std.Option.Some
      |> self.okWith "expected expression not to throw"
    );

    fits = std.document "Asserts `a ⊑ b` in the value lattice (`a |> test.fits b`)." (
      super: sub:
      sub
      |> std.Value.lte super
      |> self.okWith "expected ${std.Value.describe sub} ⊑ ${std.Value.describe super}"
    );

    notFits = std.document "Asserts `a ⋢ b` in the value lattice (`a |> test.notFits b`)." (
      super: sub:
      !(sub |> std.Value.lte super)
      |> self.okWith "expected ${std.Value.describe sub} ⋢ ${std.Value.describe super}"
    );

    implements =
      std.document
        "Asserts that object/module `object` implements structural interface `interface` (`object |> test.implements interface`)."
        (
          interface: object:
          object
          |> std.Value.implements interface
          |> self.okWith "expected ${std.Value.describe object} to implement ${std.Value.describe interface}"
        );

    notImplements =
      std.document
        "Asserts that object/module `object` does not implement structural interface `interface` (`object |> test.notImplements interface`)."
        (
          interface: object:
          !(object |> std.Value.implements interface)
          |> self.okWith "expected ${std.Value.describe object} not to implement ${std.Value.describe interface}"
        );

    equiv = std.document "Asserts `value ≡ other` in the value lattice (`value |> test.equiv other`)." (
      other: value:
      value
      |> std.Value.eq other
      |> self.okWith "expected ${std.Value.describe value} ≡ ${std.Value.describe other}"
    );

    notEquiv =
      std.document "Asserts `value ≢ other` in the value lattice (`value |> test.notEquiv other`)."
        (
          other: value:
          !(value |> std.Value.eq other)
          |> self.okWith "expected ${std.Value.describe value} ≢ ${std.Value.describe other}"
        );

    forAll =
      std.document
        "Checks predicate `pred` across every element of `list` (short-circuiting on first failure)."
        (
          label: pred: list:
          list
          |> std.List.find (value: !pred value)
          |> std.Option.mapOr self.Outcome.Pass (
            value: self.Outcome.Fail "${label}: failed for ${std.Value.describe value}"
          )
        );

    forAllPairs =
      std.document "Checks binary predicate `pred left right` across all pairs in `list × list`."
        (
          label: pred: list:
          list |> std.List.product list |> self.forAll label ({ fst, snd }: pred fst snd)
        );

    forAllTriples =
      std.document
        "Checks ternary predicate `pred first second third` across all triples in `list × list × list`."
        (
          label: pred: list:
          list
          |> std.List.flatMap (
            first:
            list
            |> std.List.product list
            |> std.List.map (
              { fst, snd }:
              {
                inherit first;
                second = fst;
                third = snd;
              }
            )
          )
          |> self.forAll label (
            {
              first,
              second,
              third,
            }:
            pred first second third
          )
        );

    run =
      std.document
        "Runs all metadata-attached tests under `node` (paths reported relative to `node`), returning `{ ok; passed; failed; failures; }`."
        (
          node:
          let
            entries = collectObject std.List.empty node;
            failures =
              entries
              |> std.List.filterMap (
                { name, outcome }:
                outcome
                |> self.Outcome.match {
                  Pass = std.Function.const std.Option.None;
                  Fail = message: std.Option.Some { inherit name message; };
                }
              );
          in
          {
            ok = std.List.isEmpty failures;
            passed = std.List.length entries |> std.Integer.sub (std.List.length failures);
            failed = std.List.length failures;
            inherit failures;
          }
        );

    run' = std.document "Like `std.test.run`, but throws a formatted error if any test fails." (
      node:
      let
        report = self.run node;
      in
      report
      |> std.throwIfNot report.ok (
        "FAIL (${std.Integer.display report.failed} failed, ${std.Integer.display report.passed} passed):\n"
        + (
          report.failures
          |> std.List.map ({ name, message }: "  - ${name}: ${message}")
          |> std.String.join "\n"
        )
      )
    );
  }
)
