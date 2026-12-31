{ std, org }:
std.document ''
  Self-aware debugging, provenance-annotated inspection, tracing, and warning helpers (`inspect`, `trace*`, `warn*`).
''
<| std.object (
  self:
  std.test.suite {
    inspectAnnotatesProvenance =
      (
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
      )
      |> std.test.eq {
        broken = "<error>";
        fn = "<function>";
        "inherited (inherited from .base)" = 1;
        "overridden (overrides .base)" = 20;
        own = 2;
        "resent (resent from .base)" = 105;
      };

    inspectShowsAmbiguousParents =
      (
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
      )
      |> std.test.eq {
        "value (inherited from .first, .second)" = "<error>";
      };

    inspectFallsBackToParentSlotNameForLocalRoot =
      (
        std.evaluate {
          base- = std.evaluate {
            inherited = 1;
          };
          own = 2;
        }
        |> self.inspect
      )
      |> std.test.eq {
        "inherited (inherited from base-)" = 1;
        own = 2;
      };

    inspectTruncatesWithHint =
      (
        {
          level1 = {
            level2 = {
              leaf = 1;
            };
          };
        }
        |> self.inspect.withDepth 1
      )
      |> std.test.eq {
        level1 = "<depth 1 reached; override with std.debug.inspect.withDepth <depth>>";
      };

    inspectHandlesCoinductiveObject =
      let
        inspected = std.Integer.Sum |> self.inspect.withDepth 2;
      in
      (
        inspected."empty (overrides .std.Reducible)" == 0
        &&
          inspected."Dual (inherited from .std.Reducible)"."Dual (inherited from .std.Reducible)"
          == "<depth 2 reached; override with std.debug.inspect.withDepth <depth>>"
      )
      |> std.test.ok;

    inspectHandlesAbstractPrototypes =
      (
        (std.Filesystem.File |> self.inspect).readTrimmed == "<error>"
        && (std.Optic |> self.inspect.withDepth 2)."invert (inherited from prototype-)" == "<error>"
      )
      |> std.test.ok;

    inspectNegativeDepthThrows = std.test.throws ({ a = 1; } |> self.inspect.withDepth (-1));

    inspectFormatsStructuredFunctionAndDerivation =
      (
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
      )
      |> std.test.eq {
        callable = "<function>";
        drv = "<derivation hello-1.0>";
        emptyAttrs = { };
        emptyList = [ ];
        structured = "<function { alpha, beta? }>";
      };

    conditionalTracesAndWarningsAreNoOpsWhenInactive =
      (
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
      )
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
                  isFunctorOnly =
                    attrs:
                    (attrs ? __functor)
                    && (attrs |> std.Attrs.keys |> std.List.all (key: key == "__functor" || key == "__functionArgs"));

                  formatFunction =
                    fn:
                    let
                      arguments = std.Function.arguments fn;
                    in
                    if std.Attrs.isEmpty arguments then
                      "<function>"
                    else
                      "<function { ${
                        arguments
                        |> std.Attrs.entries
                        |> std.List.map ({ name, value }: "${name}${value |> std.Bool.thenString "?"}")
                        |> std.String.join ", "
                      } }>";

                  annotateKey =
                    slot: key:
                    if (slot ? inherited) && !std.List.isEmpty slot.inherited then
                      "${key} (inherited from ${slot.inherited |> std.String.join ", "})"
                    else if (slot ? resent) && !std.List.isEmpty slot.resent then
                      "${key} (resent from ${slot.resent |> std.String.join ", "})"
                    else if (slot ? overrides) && !std.List.isEmpty slot.overrides then
                      "${key} (overrides ${slot.overrides |> std.String.join ", "})"
                    else
                      key;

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
                            if std.__builtins.isFunction raw then
                              formatFunction raw
                            else if std.__builtins.isAttrs raw then
                              if !(raw ? __tag) && std.isAtom raw && (raw |> std.Value.lte org.nixos.nix.Derivation) then
                                "<derivation ${raw.name or "unnamed"}>"
                              else if isFunctorOnly raw then
                                formatFunction raw
                              else if std.Attrs.isEmpty raw then
                                { }
                              else if remaining |> std.Integer.lte 0 then
                                truncated
                              else
                                raw |> std.Attrs.map (child: inspectAt maxDepth (remaining |> std.Integer.sub 1) child)
                            else if std.__builtins.isList raw then
                              if std.List.isEmpty raw then
                                [ ]
                              else if remaining |> std.Integer.lte 0 then
                                truncated
                              else
                                raw |> std.List.map (item: inspectAt maxDepth (remaining |> std.Integer.sub 1) item)
                            else
                              raw
                          )
                          (
                            mirror:
                            let
                              keys = mirror.slots |> std.Attrs.keys |> std.List.filter (name: !std.kernel.slot.isParent name);
                            in
                            if std.List.isEmpty keys then
                              if raw ? __lattice then std.Value.describe raw else { }
                            else if remaining |> std.Integer.lte 0 then
                              truncated
                            else
                              keys
                              |> std.List.map (key: {
                                name = annotateKey mirror.slots.${key} key;
                                value = inspectAt maxDepth (remaining |> std.Integer.sub 1) raw.${key};
                              })
                              |> std.Attrs.fromEntries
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
        (
          cond: message: value:
          if cond then self.trace message value else value
        );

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
        (
          cond: message: value:
          if cond then self.warn message value else value
        );

    warnIfNot =
      std.document
        "Emits a Nix evaluation warning `message` when `cond` is false, returning `value` (`value |> std.debug.warnIfNot cond message`)."
        (
          cond: message: value:
          if cond then value else self.warn message value
        );

    warnAll =
      std.document
        "Emits every warning in `messages` (in order) and returns `value` (`value |> std.debug.warnAll messages`)."
        (messages: value: messages |> std.List.fold value (acc: message: acc |> self.warn message));
  }
)
