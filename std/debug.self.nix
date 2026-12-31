{ std, org }:
std.document ''
  Tracing helpers (`trace*`).
''
<| std.define (
  self:
  std.test {
    conditionalTracesAreNoOpsWhenInactive =
      (42 |> self.traceIf false "silent") == 42
      && (self.trace |> std.Contract.lte std.Function)
      && (self.traceValue |> std.Contract.lte std.Function)
      && (self.traceWith |> std.Contract.lte std.Function)
      && (self.traceDescribe |> std.Contract.lte std.Function)
      && (self.traceCall |> std.Contract.lte std.Function)
      |> std.test.ok;
  }
  <| {
    trace = std.document "Prints `message` to stderr and returns `value` (`value |> std.debug.trace message`)." std.__builtins.trace;

    traceIf =
      std.document
        "Prints `message` to stderr when `cond` is true, returning `value` (`value |> std.debug.traceIf cond message`)."
        (cond: message: std.Function.applyIf cond (self.trace message));

    traceValue =
      std.document "Prints `value` to stderr and returns `value` (`value |> std.debug.traceValue`)."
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
  }
)
