{ std, org }:
std.document ''
  Self-aware debugging, provenance-annotated inspection, tracing, and warning helpers (`inspect`, `trace*`, `warn*`).
''
<| std.object (
  self:
  std.test.suite {
    inspectAnnotatesProvenance =
      (std.evaluate (
        std.object (root: {
          base = {
            inherited = 1;
            overridden = 10;
            resent = 100;
          };
          child = {
            base- = root.base;
            own = 2;
            overridden = 20;
            resent = std.resend (prev: prev + 5);
            fn = value: value + 1;
            broken = throw "boom";
          };
        })
      )).child
      |> self.inspect
      |> std.test.eq {
        broken = "<error>";
        fn = "<function>";
        "inherited (inherited from $.base)" = 1;
        "overridden (overrides $.base)" = 20;
        own = 2;
        "resent (resent from $.base)" = 105;
      };

    inspectShowsAmbiguousParents =
      (std.evaluate (
        std.object (root: {
          first = {
            value = 1;
          };
          second = {
            value = 2;
          };
          ambiguous = {
            first- = root.first;
            second- = root.second;
          };
        })
      )).ambiguous
      |> self.inspect
      |> std.test.eq {
        "value (inherited from $.first, $.second)" = "<error>";
      };

    inspectFallsBackToParentSlotNameForLocalRoot =
      std.evaluate {
        base- = std.evaluate {
          inherited = 1;
        };
        own = 2;
      }
      |> self.inspect
      |> std.test.eq {
        "inherited (inherited from $.base-)" = 1;
        own = 2;
      };

    inspectTruncatesWithHint =
      {
        level1 = {
          level2 = {
            leaf = 1;
          };
        };
      }
      |> self.inspect.withDepth 1
      |> std.test.eq {
        level1 = "<depth 1 reached; override with std.debug.inspect.withDepth <depth>>";
      };

    inspectHandlesCoinductiveObject =
      let
        inspected = std.Integer.Sum |> self.inspect.withDepth 2;
      in
      inspected."empty (overrides $.std.Reducible)" == 0
      &&
        inspected."Dual (inherited from $.std.Reducible)"."Dual (inherited from $.reducible-)"
        == "<depth 2 reached; override with std.debug.inspect.withDepth <depth>>"
      |> std.test.ok;

    inspectHandlesAbstractPrototypes =
      (std.Filesystem.File |> self.inspect).readTrimmed == "<error>"
      &&
        (std.Optic |> self.inspect.withDepth 2)."invert (inherited from $.std.Optic.prototype-)"
        == "<error>"
      |> std.test.ok;

    inspectNegativeDepthThrows = std.test.throws ({ a = 1; } |> self.inspect.withDepth (-1));

    inspectFormatsStructuredFunctionAndDerivation =
      {
        structured =
          {
            alpha,
            beta ? 1,
          }:
          alpha + beta;
        callable = std.callable (value: value);
        drv = {
          type = "derivation";
          name = "hello-1.0";
        };
        emptyAttrs = { };
        emptyList = [ ];
      }
      |> self.inspect.withDepth 1
      |> std.test.eq {
        callable = "<function>";
        drv = "<derivation hello-1.0>";
        emptyAttrs = { };
        emptyList = [ ];
        structured = "<function { alpha, beta? }>";
      };

    conditionalTracesAndWarningsAreNoOpsWhenInactive =
      (42 |> self.traceIf false "silent") == 42
      && (42 |> self.warnIf false "silent") == 42
      && (42 |> self.warnIfNot true "silent") == 42
      && (42 |> self.warnAll [ ]) == 42
      && (self.trace |> std.Value.lte std.Function)
      && (self.traceVal |> std.Value.lte std.Function)
      && (self.traceWith |> std.Value.lte std.Function)
      && (self.traceInspect |> std.Value.lte std.Function)
      && (self.traceCall |> std.Value.lte std.Function)
      && (self.warn |> std.Value.lte std.Function)
      |> std.test.ok;
  }
  <| {
    inspect =
      std.document ''
        Unwraps Self objects into plain `:p`-safe Nix data with slot provenance annotations (`inherited from`, `resent from`, `overrides`), stripping `__mirror` and `parent-` views, catching throwing slots, and capping recursion at depth 4; call `std.debug.inspect.withDepth <depth>` to override.
      ''
      <| std.object (
        inspectSelf:
        std.callable (inspectSelf.withDepth 4)
        // {
          withDepth =
            std.document
              "Unwraps Self objects into plain `:p`-safe Nix data up to `maxDepth` (`value |> std.debug.inspect.withDepth maxDepth`)."
              (
                let
                  formatFunction =
                    fn:
                    let
                      arguments = std.Function.arguments fn;
                    in
                    std.Attrs.isEmpty arguments
                    |> std.Bool.branch "<function>" "<function { ${
                      arguments
                      |> std.Attrs.entries
                      |> std.List.map ({ name, value }: "${name}${value |> std.Bool.thenString "?"}")
                      |> std.String.join ", "
                    } }>";

                  formatSources = sources: sources |> std.List.map std.Path.render |> std.String.join ", ";

                  annotateKey =
                    slot: key:
                    std.Option.anyOf [
                      (
                        slot ? inherited && !std.List.isEmpty slot.inherited
                        |> std.Bool.thenSome "${key} (inherited from ${formatSources slot.inherited})"
                      )
                      (
                        slot ? resent && !std.List.isEmpty slot.resent
                        |> std.Bool.thenSome "${key} (resent from ${formatSources slot.resent})"
                      )
                      (
                        slot ? overrides && !std.List.isEmpty slot.overrides
                        |> std.Bool.thenSome "${key} (overrides ${formatSources slot.overrides})"
                      )
                    ]
                    |> std.Option.unwrapOr key;

                  inspectAt =
                    maxDepth: remaining: value:
                    let
                      truncated = "<depth ${std.Integer.toString maxDepth} reached; override with std.debug.inspect.withDepth <depth>>";
                    in
                    value
                    |> org.nixos.nix.eval.try
                    |> std.Option.mapOr "<error>" (
                      raw:
                      raw
                      |> std.mirrorOf
                      |>
                        std.Option.mapOr
                          (
                            std.Option.anyOf [
                              (std.__builtins.isFunction raw |> std.Bool.thenSome (formatFunction raw))
                              (
                                std.__builtins.isAttrs raw
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (
                                      raw
                                      |> std.Value.lte org.nixos.nix.Derivation
                                      |> std.Bool.thenSome "<derivation ${raw.name or "unnamed"}>"
                                    )
                                    (std.callable.isWrapper raw |> std.Bool.thenSome (formatFunction raw))
                                    (std.Attrs.isEmpty raw |> std.Bool.thenSome { })
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr (
                                    raw |> std.Attrs.map (child: inspectAt maxDepth (remaining |> std.Integer.sub 1) child)
                                  )
                                )
                              )
                              (
                                std.__builtins.isList raw
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (std.List.isEmpty raw |> std.Bool.thenSome [ ])
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr (
                                    raw |> std.List.map (item: inspectAt maxDepth (remaining |> std.Integer.sub 1) item)
                                  )
                                )
                              )
                            ]
                            |> std.Option.unwrapOr raw
                          )
                          (
                            mirror:
                            let
                              keys = mirror.slots |> std.Attrs.keys |> std.List.filter (name: !std.kernel.slot.isParent name);
                            in
                            std.Option.anyOf [
                              (
                                std.List.isEmpty keys
                                |> std.Bool.thenSome (std.Value.isLattice raw |> std.Bool.branch (std.Value.describe raw) { })
                              )
                              (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                            ]
                            |> std.Option.unwrapOr (
                              keys
                              |> std.List.map (key: {
                                name = annotateKey mirror.slots.${key} key;
                                value = inspectAt maxDepth (remaining |> std.Integer.sub 1) raw.${key};
                              })
                              |> std.Attrs.fromEntries
                            )
                          )
                    );
                in
                maxDepth: value:
                inspectAt maxDepth maxDepth value
                |> std.throwIf (maxDepth |> std.Integer.lt 0) "std.debug.inspect.withDepth: depth must be >= 0"
              );
        }
      );

    trace = std.document "Prints `message` to stderr and returns `value` (`value |> std.debug.trace message`)." std.__builtins.trace;

    traceIf =
      std.document
        "Prints `message` to stderr when `cond` is true, returning `value` (`value |> std.debug.traceIf cond message`)."
        (cond: message: std.Function.applyIf cond (self.trace message));

    traceVal =
      std.document "Prints `value` to stderr and returns `value` (`value |> std.debug.traceVal`)."
        (value: self.trace value value);

    traceWith =
      std.document "Prints `fn value` to stderr and returns `value` (`value |> std.debug.traceWith fn`)."
        (fn: value: self.trace (fn value) value);

    traceInspect =
      std.document ''
        Deep-forces and traces `std.debug.inspect value` to stderr and returns `value`; call `std.debug.traceInspect.withDepth <depth>` to override depth.
      ''
      <| std.object (
        traceSelf:
        std.callable (traceSelf.withDepth 4)
        // {
          withDepth =
            std.document
              "Deep-forces and traces `std.debug.inspect.withDepth maxDepth value` to stderr and returns `value`."
              (
                maxDepth: value:
                let
                  inspected = value |> self.inspect.withDepth maxDepth;
                in
                value |> self.trace (inspected |> std.seq.deep inspected)
              );
        }
      );

    traceCall =
      std.document ''
        Wraps `fn` to trace `{ fn = label; input; output; }` (inspected to depth 4) on each call; call `std.debug.traceCall.withDepth <depth> label fn` to override.
      ''
      <| std.object (
        traceSelf:
        std.callable (traceSelf.withDepth 4)
        // {
          withDepth =
            std.document
              "Wraps `fn` to trace `{ fn = label; input; output; }` inspected up to `maxDepth` on each call."
              (
                maxDepth: label: fn: input:
                let
                  output = fn input |> org.nixos.nix.eval.addErrorContext "while calling '${label}'";
                  inspected =
                    {
                      fn = label;
                      inherit input output;
                    }
                    |> self.inspect.withDepth (maxDepth + 1);
                in
                output |> self.trace (inspected |> std.seq.deep inspected)
              );
        }
      );

    warn = std.document "Emits a Nix evaluation warning `message` and returns `value` (`value |> std.debug.warn message`)." std.__builtins.warn;

    warnIf =
      std.document
        "Emits a Nix evaluation warning `message` when `cond` is true, returning `value` (`value |> std.debug.warnIf cond message`)."
        (cond: message: std.Function.applyIf cond (self.warn message));

    warnIfNot =
      std.document
        "Emits a Nix evaluation warning `message` when `cond` is false, returning `value` (`value |> std.debug.warnIfNot cond message`)."
        (cond: message: std.Function.applyIfNot cond (self.warn message));

    warnAll =
      std.document
        "Emits every warning in `messages` (in order) and returns `value` (`value |> std.debug.warnAll messages`)."
        (messages: value: messages |> std.List.fold value (acc: message: acc |> self.warn message));
  }
)
