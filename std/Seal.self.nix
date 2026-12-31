{ std, org }:
std.document ''
  Unforgeable capability-based sealer/unsealer prototype (`seal`, `unseal`, `unseal'`, `unsealAttribute`, `isSealed`, `label`, `error`).

  Each object inheriting `seal- = std.Seal;` (or instantiated via `std.Seal { label = "..."; }`) allocates its own fresh private challenge/response lambda tokens:
  - `seal payload` returns an opaque, lazy, `deepSeq`-safe sealed box.
  - `unseal box` returns `Option` (`Some payload` only for boxes sealed by this object; `None` for any other value, plain function, throwing function, or box from another seal).
  - `unseal' message box` unwraps or throws `message`.
  - `unsealAttribute key value` reads `value.<key>` (if present) and unseals it as `Option`.
  - `isSealed box` authenticates without forcing `payload`.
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
        roundtrips = (custom.seal "ok" |> custom.unseal' "must unseal") |> std.test.eq "ok";
        isolatedFromParent = (self.seal 1 |> custom.unseal) |> std.test.eq std.Option.None;
      };
    callableShorthand =
      let
        first = self { label = "first"; };
        second = self { label = "second"; };
      in
      {
        roundtrips = (first.seal "ok" |> first.unseal' "must unseal") |> std.test.eq "ok";
        isolatedBetweenInstances = (first.seal 42 |> second.unseal) |> std.test.eq std.Option.None;
        isolatedFromDescendant =
          let
            child = std.evaluate { seal- = first; };
          in
          (first.seal 42 |> child.unseal) |> std.test.eq std.Option.None;
      };
    unsealAttributeChecksPresenceAndSeal =
      let
        pair = self { };
      in
      {
        missingAttribute = ({ a = 1; } |> pair.unsealAttribute "__box") |> std.test.eq std.Option.None;
        wrongValue = ({ __box = 42; } |> pair.unsealAttribute "__box") |> std.test.eq std.Option.None;
        matchingBox =
          ({ __box = pair.seal 99; } |> pair.unsealAttribute "__box") |> std.test.eq (std.Option.Some 99);
      };
    rejectsNonSealedAndForgeries = {
      nonFunction = (42 |> self.unseal) |> std.test.eq std.Option.None;
      identityFn = ((value: value) |> self.unseal) |> std.test.eq std.Option.None;
      throwingFn = ((_: throw "boom") |> self.unseal) |> std.test.eq std.Option.None;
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
      unsealBangThrows = std.test.throws (42 |> self.unseal' "bad box");
    };
    lazyAndDeepSeqSafe =
      let
        box = self.seal (throw "must not force payload");
      in
      {
        isSealedDoesNotForce = (box |> self.isSealed) |> std.test.ok;
        unsealDoesNotForce =
          (box |> self.unseal |> std.Option.mapOr false (std.Function.const true)) |> std.test.ok;
        deepSeqSafe = (42 |> std.seq.deep box) |> std.test.eq 42;
      };
  }
  <| {
    __functor =
      self: overrides:
      std.evaluate (
        {
          seal- = self;
        }
        |> std.merge overrides
      );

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
          std.__builtins.isFunction box
          |> std.Bool.branch (
            box challenge
            |> org.nixos.nix.eval.try
            |> std.Option.filter (
              result: std.__builtins.isAttrs result && (result ? response) && result.response == response
            )
            |> std.Option.map ({ payload, ... }: payload)
          ) std.Option.None
        );

    unseal' = std.document "Unseals `box` or throws `message` if invalid." (
      message: box: self.unseal box |> std.Option.expect' message
    );

    unsealAttribute =
      std.document "Reads `value.<key>` (if present on a raw Nix attrset) and unseals it as `Option`." (
        key: value: (value ? ${key}) |> std.Bool.thenSome value.${key} |> std.Option.flatMap self.unseal
      );

    isSealed =
      std.document "Returns whether `box` was sealed by this seal without forcing its payload." (
        box: self.unseal box |> std.Option.mapOr false (std.Function.const true)
      );
  }
)
