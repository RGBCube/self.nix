{ std, org }:
std.document ''
  Tracing and warning helpers (`trace*`, `warn*`).
''
<| std.define (
  self:
  std.test.suite {
    conditionalTracesAndWarningsAreNoOpsWhenInactive =
      (42 |> self.traceIf false "silent") == 42
      && (42 |> self.warnIf false "silent") == 42
      && (42 |> self.warnIfNot true "silent") == 42
      && (42 |> self.warnAll [ ]) == 42
      && (self.trace |> std.Value.lte std.Function)
      && (self.traceVal |> std.Value.lte std.Function)
      && (self.traceWith |> std.Value.lte std.Function)
      && (self.traceDescribe |> std.Value.lte std.Function)
      && (self.traceCall |> std.Value.lte std.Function)
      && (self.warn |> std.Value.lte std.Function)
      |> std.test.ok;
  }
  <| {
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

    traceDescribe =
      std.document ''
        Traces `std.describe value` to stderr and returns `value`; call `std.debug.traceDescribe.withDepth <depth>` to override depth.
      ''
      <| std.define (
        traceSelf:
        std.callable (traceSelf.withDepth 4)
        // {
          withDepth =
            std.document "Traces `std.describe.withDepth maxDepth value` to stderr and returns `value`."
              (maxDepth: value: value |> self.trace (value |> std.describe.withDepth maxDepth));
        }
      );

    traceCall =
      std.document ''
        Wraps `fn` to trace `label(input) => output` (described to depth 4) on each call; call `std.debug.traceCall.withDepth <depth> label fn` to override.
      ''
      <| std.define (
        traceSelf:
        std.callable (traceSelf.withDepth 4)
        // {
          withDepth =
            std.document "Wraps `fn` to trace `label(input) => output` described up to `maxDepth` on each call."
              (
                maxDepth: label: fn: input:
                let
                  output = fn input |> org.nixos.nix.eval.addErrorContext "while calling '${label}'";
                in
                output
                |> self.trace "${label}(${input |> std.describe.withDepth maxDepth}) => ${
                  output |> std.describe.withDepth maxDepth
                }"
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
