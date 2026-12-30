{ self, std, ... }:
let
  renderRelativePath = path: "." + (path |> std.String.join ".");

  collectSuite =
    prefix: keys: node:
    let
      name = if std.List.isEmpty keys then prefix else "${prefix}:${keys |> std.String.join "."}";
    in
    if node |> std.Value.lte self.Outcome then
      [
        {
          inherit name;
          outcome = node;
        }
      ]
    else if node |> std.Attrs.containsKey "cases" then
      collectSuite prefix keys node.cases
    else if node |> std.Value.lte std.Attrs then
      std.keysOf node |> std.List.flatMap (k: collectSuite prefix (keys ++ [ k ]) node.${k})
    else
      [
        {
          inherit name;
          outcome = self.Outcome.Fail "expected std.test.Outcome or test group, got ${std.Value.describe node}";
        }
      ];

  collectObject =
    relativePath: object:
    let
      getTests = meta: (meta ? std.test.suite) |> std.Boolean.thenSome meta.std.test.suite;
      mirror = std.mirrorOf object;
      path = renderRelativePath relativePath;
      ownTests =
        getTests mirror.metadata |> std.Option.mapOr std.List.empty (collectSuite path std.List.empty);
      slotTests =
        mirror.slots.metadata
        |> std.Attrs.entries
        |> std.List.flatMap (
          { name, value }:
          getTests value
          |> std.Option.mapOr std.List.empty (
            collectSuite (renderRelativePath (relativePath ++ [ name ])) std.List.empty
          )
        );
      childTests =
        mirror.slots.children
        |> std.Attrs.entries
        |> std.List.flatMap ({ name, value }: collectObject (relativePath ++ [ name ]) value);
    in
    ownTests ++ slotTests ++ childTests;
in
std.document ''
  In-system mirror-based test framework (`Outcome`, `suite`, `Spec`, `spec`, `run`, `run'`, assertions, and quantifiers).

  Tests attach to any object or slot via `std.test.suite { ... }` (stored on mirrors under `std.test.suite`),
  stay lazy until executed, and never pollute `slots.all` or runtime values.
  Reusable trait test prototypes are plain Self objects attached via `std.test.spec` (`std.test.spec`),
  retrieved explicitly via `(std.metadataOf Trait).std.test.spec` and composed via normal `parent-` inheritance.
''
<| std.metadata {
  std.test.suite = {
    outcomeVariant = {
      passFits = self.Outcome.Pass |> self.fits self.Outcome;
      failFits = (self.Outcome.Fail "oops") |> self.fits self.Outcome;
      matchPass =
        (
          self.Outcome.Pass
          |> self.Outcome.match {
            Pass = std.Function.const "ok";
            Fail = std.Function.id;
          }
        )
        |> self.eq "ok";
      matchFail =
        (
          self.Outcome.Fail "oops"
          |> self.Outcome.match {
            Pass = std.Function.const "ok";
            Fail = std.Function.id;
          }
        )
        |> self.eq "oops";
    };
    assertions = {
      okPass = (true |> self.ok) |> self.eq self.Outcome.Pass;
      okFail = (false |> self.ok) |> self.fits self.Outcome.Fail;
      notOkPass = (false |> self.notOk) |> self.eq self.Outcome.Pass;
      notOkFail = (true |> self.notOk) |> self.fits self.Outcome.Fail;
      okWithMsg = (false |> self.okWith "boom") |> self.eq (self.Outcome.Fail "boom");
      eqNe = ((1 |> self.eq 1) == self.Outcome.Pass && (1 |> self.ne 2) == self.Outcome.Pass) |> self.ok;
      throwsNotThrows =
        (
          (self.throws (throw "boom")) == self.Outcome.Pass
          && (self.notThrows 42) == self.Outcome.Pass
          && (self.notThrows (throw "boom") |> std.Value.lte self.Outcome.Fail)
        )
        |> self.ok;
      fitsNotFits =
        (
          (1 |> self.fits std.Integer) == self.Outcome.Pass
          && ("a" |> self.notFits std.Integer) == self.Outcome.Pass
        )
        |> self.ok;
      equivNotEquiv =
        (
          (std.Integer |> self.equiv std.Integer) == self.Outcome.Pass
          && (std.Integer |> self.notEquiv std.String) == self.Outcome.Pass
        )
        |> self.ok;
      implementsNotImplements =
        (
          (std.Integer.Sum |> self.implements std.Reducible) == self.Outcome.Pass
          && ({ } |> self.notImplements std.Reducible) == self.Outcome.Pass
        )
        |> self.ok;
      forAllShortCircuits =
        (
          [
            1
            2
            3
          ]
          |> self.forAll "lt2" (x: x < 2)
        )
        |> self.eq (self.Outcome.Fail "lt2: failed for 2");
    };
    runnerReportsFailure =
      let
        sample = std.evaluate {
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
      (
        !report.ok
        && report.passed == 1
        && report.failed == 1
        &&
          (std.List.head' report.failures) == {
            name = ".probe:bad";
            message = "nope";
          }
        && (std.List.head' localReport.failures).name == ".:bad"
      )
      |> self.ok;
    runThrowsOnFailure =
      let
        sample = std.evaluate {
          probe = self.suite { bad = false |> self.ok; } <| { };
        };
      in
      self.throws (self.run' sample.probe);
  };
}
<| {
  Outcome =
    std.document "Result of a single test assertion (`Pass` or `Fail <message>`)."
    <| std.object (
      { self, std, ... }:
      {
        variant- = std.Value.Variant { inherit (self) Pass Fail; };
        Pass = std.Value.Unit "std.test.Outcome.Pass";
        Fail = std.Value.Data "std.test.Outcome.Fail" std.String;
      }
    );

  suite = std.document "Attaches a test suite to any object or slot mirror under `std.test.suite`." (
    tests: std.metadata { std.test.suite = tests; }
  );

  Spec =
    std.document "Base prototype for reusable Self test specifications (`target`, `values`)."
    <| std.object (
      { std, ... }:
      {
        target = std.Value.abstract std.Any;
        values = std.Value.abstract std.List;
      }
    );

  spec =
    std.document
      "Attaches a reusable Self test specification prototype to an object mirror under `std.test.spec`."
      (s: std.metadata { std.test.spec = s; });

  okWith = std.document "Asserts that a boolean is `true` with a custom failure message." (
    message: cond: if cond then self.Outcome.Pass else self.Outcome.Fail message
  );

  ok = std.document "Asserts that a boolean is `true`." (self.okWith "assertion failed");
  notOk = std.document "Asserts that a boolean is `false`." (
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

  throws = std.document "Asserts that forcing `expr` throws an evaluation error." (
    expr: !(builtins.tryEval expr).success |> self.okWith "expected expression to throw"
  );

  notThrows = std.document "Asserts that forcing `expr` succeeds without throwing." (
    expr: (builtins.tryEval expr).success |> self.okWith "expected expression not to throw"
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

  equiv = std.document "Asserts `a ≡ b` in the value lattice (`a |> test.equiv b`)." (
    other: a:
    a
    |> std.Value.eq other
    |> self.okWith "expected ${std.Value.describe a} ≡ ${std.Value.describe other}"
  );

  notEquiv = std.document "Asserts `a ≢ b` in the value lattice (`a |> test.notEquiv b`)." (
    other: a:
    !(a |> std.Value.eq other)
    |> self.okWith "expected ${std.Value.describe a} ≢ ${std.Value.describe other}"
  );

  forAll =
    std.document
      "Checks predicate `pred` across every element of `xs` (short-circuiting on first failure)."
      (
        label: pred: xs:
        xs
        |> std.List.find (x: !pred x)
        |> std.Option.mapOr self.Outcome.Pass (
          x: self.Outcome.Fail "${label}: failed for ${std.Value.describe x}"
        )
      );

  forAllPairs = std.document "Checks binary predicate `pred a b` across all pairs in `xs × xs`." (
    label: pred: xs:
    xs |> std.List.product xs |> self.forAll label ({ fst, snd }: pred fst snd)
  );

  forAllTriples =
    std.document "Checks ternary predicate `pred a b c` across all triples in `xs × xs × xs`."
      (
        label: pred: xs:
        xs
        |> std.List.flatMap (
          a:
          xs
          |> std.List.product xs
          |> std.List.map (
            { fst, snd }:
            {
              inherit a;
              b = fst;
              c = snd;
            }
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
    std.document
      "Runs all mirror-attached tests under `node` (paths reported relative to `node`), returning `{ ok; passed; failed; failures; }`."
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
          passed = std.List.length entries - std.List.length failures;
          failed = std.List.length failures;
          inherit failures;
        }
      );

  run' = std.document "Like `std.test.run`, but throws a formatted error if any test fails." (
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
}
