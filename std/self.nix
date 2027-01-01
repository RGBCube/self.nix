{ std }:
let
  callable = fn: { __functor = _: fn; };
in
{
  document =
    std.metadata {
      std.document = "Attaches markdown documentation (`std.document` in metadata) to any value or Self object; inherits `std.Annotation`.";
    }
    <| {
      annotation- = std.Annotation;
      attach = std.resend (
        prev: text:
        text
        |> std.String.stripEnd "\n"
        |> std.Option.unwrapOr text
        |> prev
      );
    };

  alias =
    std.document "Attaches searchable alternative names (`std.alias` in metadata, normalized to `List String`) to any object or slot for discoverability and future LSP lookup; inherits `std.Annotation`."
    <| std.test {
      normalizesString =
        (std.object {
          sample = std.alias "foo" <| { };
        }).sample
        |> std.alias.of
        |> std.test.eq (std.Option.Some [ "foo" ]);
      keepsList =
        (std.object {
          sample =
            std.alias [
              "foo"
              "bar"
            ]
            <| { };
        }).sample
        |> std.alias.of
        |> std.test.eq (
          std.Option.Some [
            "foo"
            "bar"
          ]
        );
    }
    <| {
      annotation- = std.Annotation;
      attach = std.resend (
        prev: names:
        names
        |> std.Contract.check std.String
        |> std.Option.mapOr (names |> std.Contract.check' (std.List std.String)) std.List.pure
        |> prev
      );
    };

  throwIf =
    std.document "Returns `value` unchanged when `cond` is false, or throws `message` when true (`value |> std.throwIf cond message`)."
    <| std.test {
      falseReturnsValue = 42 |> std.throwIf false "boom" |> std.test.eq 42;
      trueThrows = 42 |> std.throwIf true "boom" |> std.test.throws;
    }
    <| (
      cond: message: value:
      cond |> std.Bool.branch (throw message) value
    );

  throwIfNot =
    std.document "Returns `value` unchanged when `cond` is true, or throws `message` when false (`value |> std.throwIfNot cond message`)."
    <| std.test {
      trueReturnsValue = 42 |> std.throwIfNot true "boom" |> std.test.eq 42;
      falseThrows = 42 |> std.throwIfNot false "boom" |> std.test.throws;
    }
    <| (
      cond: message: value:
      value |> std.throwIf (!cond) message
    );

  warn =
    std.document "Emits a Nix evaluation warning `message` and returns `value` (`value |> std.warn message`)."
    <| std.test {
      fitsFunction = std.warn |> std.test.fits std.Function;
    }
    <| std.__builtins.warn;

  warnIf =
    std.document "Emits a Nix evaluation warning `message` when `cond` is true, returning `value` (`value |> std.warnIf cond message`)."
    <| std.test {
      falseIsNoOp = 42 |> std.warnIf false "silent" |> std.test.eq 42;
    }
    <| (cond: message: std.Function.applyIf cond (std.warn message));

  warnIfNot =
    std.document "Emits a Nix evaluation warning `message` when `cond` is false, returning `value` (`value |> std.warnIfNot cond message`)."
    <| std.test {
      trueIsNoOp = 42 |> std.warnIfNot true "silent" |> std.test.eq 42;
    }
    <| (cond: message: std.Function.applyIfNot cond (std.warn message));

  warnAll =
    std.document "Emits every warning in `messages` (in order) and returns `value` (`value |> std.warnAll messages`)."
    <| std.test {
      emptyIsNoOp = 42 |> std.warnAll [ ] |> std.test.eq 42;
    }
    <| (messages: value: messages |> std.List.fold value (acc: message: acc |> std.warn message));

  seq =
    std.document ''
      Forces `forced` to weak head normal form before returning `value` (`value |> std.seq forced`); call `std.seq.deep` to force deeply.
    ''
    <| std.test {
      forcesFirst = 42 |> std.seq (throw "forced") |> std.test.throws;
      returnsSecond = 42 |> std.seq 1 |> std.test.eq 42;
      fitsFunction = std.seq |> std.test.fits std.Function;
      deepForcesNested = 42 |> std.seq.deep { inner = throw "deep"; } |> std.test.throws;
      deepReturnsSecond = 42 |> std.seq.deep { inner = 1; } |> std.test.eq 42;
    }
    <|
      callable std.__builtins.seq
      // {
        deep = std.document "Forces `forced` deeply (`builtins.deepSeq`) before returning `value` (`value |> std.seq.deep forced`)." std.__builtins.deepSeq;
      };

  callable =
    std.document "Nix `__functor`/`__functionArgs` callable wrapper primitives (`std.callable fn`, `withArguments`, `withSelf`, `is`, `isWrapper`, `argumentsOf`)."
    <| std.metadata {
      std.test = {
        callsUnderlying = std.callable (value: value + 1) 41 |> std.test.eq 42;
        fitsFunction = std.callable std.Function.id |> std.test.fits std.Function;
        withArgumentsDeclaresArgs =
          std.callable.withArguments { a.required = true; } (arguments: arguments)
          |> std.Function.arguments
          |> std.test.eq { a.required = true; };
        isWrapperDetectsPlainCallable =
          (std.callable std.Function.id |> std.callable.isWrapper)
          && !(std.callable std.Function.id // { extra = 1; } |> std.callable.isWrapper)
          |> std.test.ok;
      };
    }
    <| {
      __functor = _: callable;
      withArguments = arguments: fn: {
        __functor = _: fn;
        __functionArgs = arguments |> std.Attrs.map ({ required, ... }: !required);
      };
      withSelf = fn: { __functor = fn; };
      is = value: value ? __functor && std.__builtins.isFunction value.__functor;
      isWrapper =
        attrs:
        attrs ? __functor
        && (attrs |> std.Attrs.keys |> std.List.all (key: key == "__functor" || key == "__functionArgs"));
      argumentsOf =
        fn:
        fn ? __functor
        |> std.Bool.thenSome (
          fn ? __functionArgs
          |>
            std.Bool.branch
              (
                fn.__functionArgs
                |> std.Attrs.map (hasDefault: {
                  required = !hasDefault;
                })
              )
              (fn.__functor fn |> std.Contract.check std.Function |> std.Option.mapOr { } std.Function.arguments)
        );
    };
}
