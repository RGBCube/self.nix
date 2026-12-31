{ std, org }:
std.document ''
  Unforgeable capability-based sealer/unsealer prototype (`seal`, `unseal`, `label`, `error`).

  Each object inheriting `seal- = std.Seal;` (or instantiated via `std.Seal { label = "..."; }`) allocates its own fresh private challenge/response lambda tokens:
  - `seal payload` returns an opaque, lazy, `deepSeq`-safe sealed box.
  - `unseal box` returns `Option` (`Some payload` only for boxes sealed by this object; `None` for any other value, plain function, throwing function, or box from another seal).
''
<| std.object (
  self:
  let
    challenge = {
      _ = _: self.label;
    };
    response = {
      _ = _: self.error;
    };
  in
  std.test.suite {
    roundtrip = (self.seal 42 |> self.unseal) |> std.test.eq (std.Option.Some 42);
    inheritedObjectIsFreshSelfObject =
      let
        custom = std.evaluate {
          seal- = self;
          label = "custom";
        };
      in
      {
        isSelfObject = std.isObject custom |> std.test.ok;
        preservesLabel = custom.label |> std.test.eq "custom";
        roundtrips = (custom.seal "ok" |> custom.unseal) |> std.test.eq (std.Option.Some "ok");
        isolatedFromParent = (self.seal 1 |> custom.unseal) |> std.test.eq std.Option.None;
      };
    callableShorthand =
      let
        first = self { label = "first"; };
        second = self { label = "second"; };
      in
      {
        roundtrips = (first.seal "ok" |> first.unseal) |> std.test.eq (std.Option.Some "ok");
        isolatedBetweenInstances = (first.seal 42 |> second.unseal) |> std.test.eq std.Option.None;
        isolatedFromDescendant =
          (first.seal 42 |> (std.evaluate { seal- = first; }).unseal) |> std.test.eq std.Option.None;
      };
    rejectsNonSealedAndForgeries = {
      nonFunction = (42 |> self.unseal) |> std.test.eq std.Option.None;
      identityFunction = ((value: value) |> self.unseal) |> std.test.eq std.Option.None;
      functorForgery =
        (
          {
            __functor = _: candidate: {
              response = candidate;
              payload = "forged";
            };
          }
          |> self.unseal
        )
        |> std.test.eq std.Option.None;
      throwingFunction = ((_: throw "boom") |> self.unseal) |> std.test.eq std.Option.None;
      echoForgery =
        (
          (candidate: {
            response = candidate;
            payload = "forged";
          })
          |> self.unseal
        )
        |> std.test.eq std.Option.None;
      directCallThrows = std.test.throws ((self.seal 42) { });
    };
    lazyAndDeepSeqSafe =
      let
        box = self.seal (throw "must not force payload");
      in
      {
        unsealDoesNotForce =
          (box |> self.unseal |> std.Option.mapOr false (std.Function.const true)) |> std.test.ok;
        deepSeqSafe = (42 |> std.seq.deep box) |> std.test.eq 42;
      };
  }
  <| (
    std.callable (
      overrides:
      std.evaluate (
        {
          seal- = self;
        }
        |> std.merge overrides
      )
    )
    // {
      label = "sealed";
      error = "std.Seal: invalid key";

      seal = std.document "Seals `payload` into an opaque, lazy, `deepSeq`-safe box." (
        payload:
        {
          ${self.label} =
            candidate:
            (candidate == challenge)
            |> std.Bool.branch {
              inherit response payload;
            } (throw self.error);
        }
        |> std.Attrs.values
        |> std.List.head'
      );

      unseal =
        std.document
          "Unseals a box created by this seal as `Option`, returning `None` for any other value or forgery."
          (
            box:
            (box |> std.Value.lte std.Function)
            |> std.Bool.branch (
              box challenge
              |> org.nixos.nix.eval.try
              |> std.Option.filter (
                result: (result |> std.Value.lte std.Attrs) && (result ? response) && result.response == response
              )
              |> std.Option.map ({ payload, ... }: payload)
            ) std.Option.None
          );
    }
  )
)
