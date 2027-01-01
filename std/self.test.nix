{ std, org }:
{
  Test =
    std.document "Base prototype for reusable Self test specifications (`target`, `values`)."
    <| {
      target = std.Contract.abstract std.Any;
      values = std.Contract.abstract std.List;
    };

  test =
    std.document ''
      In-system metadata-based test framework (`annotation- = std.Annotation`, `Outcome`, `discover`, `run`, `run'`, assertions, and quantifiers).

      Tests and reusable test prototypes (`test- = std.Test`) attach to any object or slot via `std.test { ... }` (stored in metadata under `std.test`), stay lazy until executed, and compose via normal `parent-` inheritance (`reducible- = std.test.of' std.Reducible`).
      Tests with an abstract `target` are skipped; concrete tests with any remaining abstract fixture fail loudly.
    ''
    <| std.define (
      self:
      std.metadata {
        std.test = {
          outcomeVariant = {
            passFits = self.Outcome.Pass |> self.fits self.Outcome;
            skipFits = self.Outcome.Skip "pending" |> self.fits self.Outcome;
            failFits = self.Outcome.Fail "oops" |> self.fits self.Outcome;
            matchPass =
              self.Outcome.Pass
              |> self.Outcome.match {
                Pass = std.Function.const "ok";
                Skip = msg: "skip:${msg}";
                Fail = std.Function.id;
              }
              |> self.eq "ok";
            matchSkip =
              self.Outcome.Skip "abstract"
              |> self.Outcome.match {
                Pass = std.Function.const "ok";
                Skip = msg: "skip:${msg}";
                Fail = std.Function.id;
              }
              |> self.eq "skip:abstract";
            matchFail =
              self.Outcome.Fail "oops"
              |> self.Outcome.match {
                Pass = std.Function.const "ok";
                Skip = msg: "skip:${msg}";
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
            skipAndSkipIf =
              self.skip "later" == self.Outcome.Skip "later"
              && (throw "lazy when skipped" |> self.skipIf true "not ready") == self.Outcome.Skip "not ready"
              && (true |> self.ok |> self.skipIf false "not skipped") == self.Outcome.Pass
              |> self.ok;
            eqNe = (1 |> self.eq 1) == self.Outcome.Pass && (1 |> self.ne 2) == self.Outcome.Pass |> self.ok;
            throwsNotThrows =
              (throw "boom" |> self.throws) == self.Outcome.Pass
              && (42 |> self.notThrows) == self.Outcome.Pass
              && (throw "boom" |> self.notThrows |> std.Contract.lte self.Outcome.Fail)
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
          pureRunnerAndDiscovery =
            let
              sample = std.object {
                probe =
                  self {
                    good = true |> self.ok;
                    skipped = self.skip "wip";
                    bad = false |> self.okWith "nope";
                  }
                  <| { };
              };
              direct = sample.probe |> self.of' |> self.run;
              discovered = sample |> self.discover |> self.run;
              localDiscovered = sample.probe |> self.discover |> self.run;
            in
            direct == {
              "$:good" = self.Outcome.Pass;
              "$:skipped" = self.Outcome.Skip "wip";
              "$:bad" = self.Outcome.Fail "nope";
            }
            &&
              discovered == {
                "$.probe:good" = self.Outcome.Pass;
                "$.probe:skipped" = self.Outcome.Skip "wip";
                "$.probe:bad" = self.Outcome.Fail "nope";
              }
            && localDiscovered == direct
            |> self.ok;
          runBangReportsAndThrows = {
            passing =
              {
                a = true |> self.ok;
                b = self.skip "later";
              }
              |> self.run'
              |> self.eq {
                "$:a" = self.Outcome.Pass;
                "$:b" = self.Outcome.Skip "later";
                passed = 1;
                skipped = 1;
              };
            failingThrows = { bad = false |> self.ok; } |> self.run' |> self.throws;
          };
          abstractTargetSkips =
            std.Reducible
            |> self.of'
            |> self.run
            |> self.eq {
              "$" = self.Outcome.Skip "abstract target";
            };
          missingFixtureFailsLoudly =
            {
              test- = std.Test;
              target = std.Bool;
              cases.a = true |> self.ok;
            }
            |> std.object
            |> self.run
            |> self.eq {
              "$" = self.Outcome.Fail "missing required test fixture(s): values";
            };
          annotationAccessors =
            (std.Reducible |> self.of |> std.Contract.lte std.Option.Some)
            && (std.Bool |> self.of |> std.Contract.lte std.Option.Some)
            && (42 |> self.of) == std.Option.None
            && (std.object { } |> self.of) == std.Option.None
            |> self.ok;
          ofBangThrowsWhenMissing = std.object { } |> self.of' |> self.throws;
        };
      }
      <| {
        annotation- = std.Annotation;

        Outcome =
          std.document "Result of a single test assertion (`Pass`, `Skip <reason>`, or `Fail <message>`)."
          <| std.define (self: {
            contract- = std.Contract.Variant { inherit (self) Pass Skip Fail; };
            Pass = std.Contract.Unit "std.test.Outcome.Pass";
            Skip = std.Contract.Data "std.test.Outcome.Skip" std.String;
            Fail = std.Contract.Data "std.test.Outcome.Fail" std.String;
          });

        okWith = std.document "Asserts that a bool is `true` with a custom failure message." (
          message: std.Bool.branch self.Outcome.Pass (self.Outcome.Fail message)
        );

        ok = std.document "Asserts that a bool is `true`." (self.okWith "assertion failed");
        notOk = std.document "Asserts that a bool is `false`." (
          cond: !cond |> self.okWith "expected false, got true"
        );

        skip = std.document "Skips a test with `reason` (`std.test.Outcome.Skip reason`)." self.Outcome.Skip;

        skipIf =
          std.document
            "Skips a test with `reason` when `cond` is true, keeping `outcome` lazy (`outcome |> std.test.skipIf cond reason`)."
            (
              cond: reason: outcome:
              cond |> std.Bool.branch (self.Outcome.Skip reason) outcome
            );

        eq = std.document "Asserts `actual == expected` (`actual |> std.test.eq expected`)." (
          expected: actual:
          actual == expected
          |> self.okWith "expected ${std.Contract.describe expected}, got ${std.Contract.describe actual}"
        );

        ne = std.document "Asserts `actual != unexpected` (`actual |> std.test.ne unexpected`)." (
          unexpected: actual:
          actual != unexpected
          |> self.okWith "expected value different from ${std.Contract.describe unexpected}"
        );

        throws = std.document "Asserts that forcing `expression` throws an evaluation error." (
          expression:
          expression
          |> org.nixos.nix.eval.try
          |> std.Contract.lte std.Option.None
          |> self.okWith "expected expression to throw"
        );

        notThrows = std.document "Asserts that forcing `expression` succeeds without throwing." (
          expression:
          expression
          |> org.nixos.nix.eval.try
          |> std.Contract.lte std.Option.Some
          |> self.okWith "expected expression not to throw"
        );

        fits = std.document "Asserts `a ⊑ b` in `std.Contract` (`a |> std.test.fits b`)." (
          super: sub:
          sub
          |> std.Contract.lte super
          |> self.okWith "expected ${std.Contract.describe sub} ⊑ ${std.Contract.describe super}"
        );

        notFits = std.document "Asserts `a ⋢ b` in `std.Contract` (`a |> std.test.notFits b`)." (
          super: sub:
          !(sub |> std.Contract.lte super)
          |> self.okWith "expected ${std.Contract.describe sub} ⋢ ${std.Contract.describe super}"
        );

        implements =
          std.document
            "Asserts that `object` implements `spec`'s contract (`object |> std.test.implements spec`)."
            (
              spec: object:
              object
              |> std.Contract.implements spec
              |> self.okWith "expected ${std.Contract.describe object} to implement ${std.Contract.describe spec}"
            );

        notImplements =
          std.document
            "Asserts that `object` does not implement `spec`'s contract (`object |> std.test.notImplements spec`)."
            (
              spec: object:
              !(object |> std.Contract.implements spec)
              |> self.okWith "expected ${std.Contract.describe object} not to implement ${std.Contract.describe spec}"
            );

        equiv =
          std.document "Asserts `value ≡ other` in `std.Contract` (`value |> std.test.equiv other`)."
            (
              other: value:
              value
              |> std.Contract.eq other
              |> self.okWith "expected ${std.Contract.describe value} ≡ ${std.Contract.describe other}"
            );

        notEquiv =
          std.document "Asserts `value ≢ other` in `std.Contract` (`value |> std.test.notEquiv other`)."
            (
              other: value:
              !(value |> std.Contract.eq other)
              |> self.okWith "expected ${std.Contract.describe value} ≢ ${std.Contract.describe other}"
            );

        forAll =
          std.document
            "Checks predicate `pred` across every element of `list` (short-circuiting on first failure)."
            (
              label: pred: list:
              list
              |> std.List.find (value: !pred value)
              |> std.Option.mapOr self.Outcome.Pass (
                value: self.Outcome.Fail "${label}: failed for ${std.Contract.describe value}"
              )
            );

        forAllPairs =
          std.document "Checks binary predicate `pred left right` across all pairs in `list × list`."
            (
              label: pred: list:
              list |> std.List.product list |> self.forAll label ({ _0, _1 }: pred _0 _1)
            );

        forAllTriples =
          std.document
            "Checks ternary predicate `pred first second third` across all triples in `list × list × list`."
            (
              label: pred: list:
              list
              |> std.List.flatMap (
                _0:
                list
                |> std.List.product list
                |> std.List.map (pair: {
                  inherit _0;
                  _1 = pair._0;
                  _2 = pair._1;
                })
              )
              |> self.forAll label (
                {
                  _0,
                  _1,
                  _2,
                }:
                pred _0 _1 _2
              )
            );

        discover =
          std.document
            "Discovers all `std.test` annotations under `node` as a test map keyed by relative `std.Path` (`node |> std.test.discover |> std.test.run'`)."
            (
              node:
              node
              |> self.toList
              |> std.List.map (
                {
                  path,
                  annotation,
                  ...
                }:
                {
                  name = std.Path.display path;
                  value = annotation;
                }
              )
              |> std.Attrs.fromEntries
            );

        run =
          std.document
            "Runs `test` (pure, non-meta: pass a standalone test, `obj |> std.test.of'`, or `root |> std.test.discover`), returning a 1:1 `$`-anchored `std.Attrs std.test.Outcome`."
            (
              let
                collectGroup =
                  prefix: keys: node:
                  let
                    name = std.List.isEmpty keys |> std.Bool.branch prefix "${prefix}:${keys |> std.String.join "."}";
                  in
                  std.Option.anyOf [
                    (
                      node
                      |> std.Contract.lte self.Outcome
                      |> std.Bool.thenSome [
                        {
                          inherit name;
                          value = node;
                        }
                      ]
                    )
                    (
                      node
                      |> std.Attrs.containsKey "cases"
                      |> std.Bool.thenSome (
                        let
                          abstractFixtures =
                            node
                            |> std.Attrs.keys
                            |> std.List.filter (slot: slot != "cases" && node.${slot} == std.Contract.Abstract);
                        in
                        std.Option.anyOf [
                          (
                            (node |> std.Attrs.containsKey "target") && node.target == std.Contract.Abstract
                            |> std.Bool.thenSome [
                              {
                                inherit name;
                                value = self.Outcome.Skip "abstract target";
                              }
                            ]
                          )
                          (
                            !std.List.isEmpty abstractFixtures
                            |> std.Bool.thenSome [
                              {
                                inherit name;
                                value = self.Outcome.Fail "missing required test fixture(s): ${
                                  abstractFixtures |> std.String.join ", "
                                }";
                              }
                            ]
                          )
                        ]
                        |> std.Option.unwrapOr (collectGroup prefix keys node.cases)
                      )
                    )
                    (
                      node
                      |> std.Contract.lte std.Attrs
                      |> std.Bool.thenSome (
                        node |> std.Attrs.keys |> std.List.flatMap (key: collectGroup prefix (keys ++ [ key ]) node.${key})
                      )
                    )
                  ]
                  |> std.Option.unwrapOr [
                    {
                      inherit name;
                      value = self.Outcome.Fail "expected std.test.Outcome or test group, got ${std.Contract.describe node}";
                    }
                  ]
                  |> org.nixos.nix.eval.addErrorContext "while evaluating test '${name}'";
              in
              test:
              !(test |> std.Contract.lte self.Outcome)
              && !(test |> std.Attrs.containsKey "cases")
              && (test |> std.Contract.lte std.Attrs)
              && !std.Attrs.isEmpty test
              && (test |> std.Attrs.keys |> std.List.all (key: key == "$" || (key |> std.String.startsWith "$.")))
              |> std.Bool.branch (
                test
                |> std.Attrs.entries
                |> std.List.flatMap ({ name, value }: collectGroup name std.List.empty value)
              ) (collectGroup "$" std.List.empty test)
              |> std.Attrs.fromEntries
            );

        run' =
          std.document
            "Like `std.test.run`, throwing a formatted report if any test fails, otherwise returning the 1:1 outcome map with `passed` and `skipped` counts."
            (
              test:
              let
                outcomes = self.run test;
                counts =
                  outcomes
                  |> std.Attrs.entries
                  |>
                    std.List.fold
                      {
                        passed = 0;
                        skipped = 0;
                        failures = std.List.empty;
                      }
                      (
                        acc:
                        { name, value }:
                        value
                        |> self.Outcome.match {
                          Pass = _: acc // { passed = acc.passed |> std.Integer.add 1; };
                          Skip = _: acc // { skipped = acc.skipped |> std.Integer.add 1; };
                          Fail =
                            message:
                            acc
                            // {
                              failures = acc.failures ++ [
                                { inherit name message; }
                              ];
                            };
                        }
                      );
              in
              outcomes
              // {
                inherit (counts) passed skipped;
              }
              |> std.throwIf (!std.List.isEmpty counts.failures) (
                "FAIL (${std.Integer.display (std.List.length counts.failures)} failed, ${std.Integer.display counts.passed} passed, ${std.Integer.display counts.skipped} skipped):\n"
                + (
                  counts.failures
                  |> std.List.map ({ name, message }: "  - ${name}: ${message}")
                  |> std.String.join "\n"
                )
              )
            );
      }
    );
}
