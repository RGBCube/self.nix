{ std }:
std.document ''
  Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Chainable`, `FallbackEmpty`, `Filterable`, `Traversable`, `First`/`Last` Reducibles).
''
<| std.alias [ "Maybe" ]
<| std.define (
  self:
  std.test {
    chainable- = std.test.of' std.Chainable;
    fallbackEmpty- = std.test.of' std.FallbackEmpty;
    filterable- = std.test.of' std.Filterable;
    traversable- = std.test.of' std.Traversable;

    target = self;
    values = [
      self.None
      (self.Some 1)
      (self.Some 2)
    ];
    sample = 5;
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
    pred = std.Integer.gt 1;
    lifted1 = self.Some (std.Integer.add 10);
    lifted2 = self.Some (std.Integer.mul 2);
    bind1 = value: value |> std.Integer.gt 0 |> std.Bool.thenSome (value |> std.Integer.add 1);
    bind2 = value: self.Some (value |> std.Integer.mul 2);

    cases = {
      sequenceAllSome =
        [
          (self.Some 1)
          (self.Some 2)
        ]
        |> std.List.sequence self
        |> std.test.eq (
          self.Some [
            1
            2
          ]
        );
      sequenceWithNone =
        [
          (self.Some 1)
          self.None
        ]
        |> std.List.sequence self
        |> std.test.eq self.None;
      voidUsesUnit = self.Some 1 |> self.void |> std.test.eq (self.Some std.Unit);
      guardUsesUnit = self.guard true |> std.test.eq (self.Some std.Unit);
      xorBothSome = self.Some 1 |> self.xor (self.Some 2) |> std.test.eq self.None;
      xorOneSome = self.Some 1 |> self.xor self.None |> std.test.eq (self.Some 1);
      toResult = self.None |> self.toResult "err" |> std.test.eq (std.Result.Err "err");
      fromResult = std.Result.Ok 4 |> self.fromResult |> std.test.eq (self.Some 4);
      orAlias = self.None |> self.or (self.Some 5) |> std.test.eq (self.Some 5);
      anyOf =
        self.anyOf [
          self.None
          (self.Some 7)
          (self.Some 9)
        ]
        |> std.test.eq (self.Some 7);
      isSomeAndIsNone =
        (self.Some 1 |> self.isSome)
        && !(self.None |> self.isSome)
        && (self.None |> self.isNone)
        && !(self.Some 1 |> self.isNone)
        |> std.test.ok;
      takeIfAndNot =
        (5 |> self.takeIf true) == self.Some 5
        && (5 |> self.takeIf false) == self.None
        && (5 |> self.takeIfNot false) == self.Some 5
        && (5 |> self.takeIfNot true) == self.None
        && (5 |> self.takeIfBy (std.Integer.gt 0)) == self.Some 5
        && (-1 |> self.takeIfBy (std.Integer.gt 0)) == self.None
        && (5 |> self.takeIfNotBy (std.Integer.lt 0)) == self.Some 5
        && (-1 |> self.takeIfNotBy (std.Integer.lt 0)) == self.None
        |> std.test.ok;
    };
  }
  <|
    std.Contract.Parameterized (Option: Option std.Any) (
      value:
      std.Function.fix (
        Option:
        std.Contract.Variant { inherit (Option) Some None; }
        // {
          None = std.Contract.Unit "std.Option.None";
          Some = std.Contract.Data "std.Option.Some" value;
        }
      )
    )
    // {
      chainable- = std.Chainable;
      fallbackEmpty- = std.FallbackEmpty;
      filterable- = std.Filterable;
      traversable- = std.Traversable;

      pure = self.Some;
      empty = self.None;
      filterMap = self.flatMap;

      isEmpty = self.match {
        Some = std.Function.const false;
        None = std.Function.const true;
      };
      isSome = option: !(self.isEmpty option);
      isNone = self.isEmpty;

      unwrap' = self.match {
        Some = std.Function.id;
        None = std.Function.const (throw "std.Option.unwrap': called on None");
      };

      expect' =
        message:
        self.match {
          Some = std.Function.id;
          None = std.Function.const (throw message);
        };

      unwrapOr =
        std.alias [
          "unwrapOrElse"
          "fromMaybe"
        ]
        <| (
          default:
          self.match {
            Some = std.Function.id;
            None = std.Function.const default;
          }
        );

      map =
        fn:
        self.match {
          Some = value: self.Some (fn value);
          None = std.Function.const self.None;
        };

      mapOr =
        std.alias [
          "mapOrElse"
          "maybe"
        ]
        <| (
          default: fn:
          self.match {
            Some = fn;
            None = std.Function.const default;
          }
        );

      flatMap =
        fn:
        self.match {
          Some = fn;
          None = std.Function.const self.None;
        };

      filter =
        pred:
        self.match {
          Some = value: pred value |> std.Bool.thenSome value;
          None = std.Function.const self.None;
        };

      toList = self.match {
        Some = std.List.pure;
        None = std.Function.const std.List.empty;
      };

      takeIf =
        std.document
          "Returns `Some value` if `cond` is true, else `None` (`value |> std.Option.takeIf cond`)."
          (cond: value: cond |> std.Bool.thenSome value);

      takeIfNot =
        std.document
          "Returns `Some value` if `cond` is false, else `None` (`value |> std.Option.takeIfNot cond`)."
          (cond: value: !cond |> std.Bool.thenSome value);

      takeIfBy =
        std.document "Returns `Some value` if `pred value` is true, else `None` (`value |> std.Option.takeIfBy pred`)."
        <| std.alias [ "fromPredicate" ]
        <| (pred: value: pred value |> std.Bool.thenSome value);

      takeIfNotBy =
        std.document
          "Returns `Some value` if `pred value` is false, else `None` (`value |> std.Option.takeIfNotBy pred`)."
          (pred: value: pred value |> std.Bool.not |> std.Bool.thenSome value);

      or =
        other:
        self.match {
          Some = self.Some;
          None = std.Function.const other;
        };

      fold =
        init: fn:
        self.match {
          Some = value: fn init value;
          None = std.Function.const init;
        };

      traverse =
        applicable: fn:
        self.match {
          Some = value: fn value |> applicable.map self.Some;
          None = std.Function.const (applicable.pure self.None);
        };

      xor =
        other:
        self.match {
          Some =
            value:
            other
            |> self.match {
              Some = std.Function.const self.None;
              None = std.Function.const (self.Some value);
            };
          None = std.Function.const other;
        };

      toResult =
        std.document "Converts `Option<T>` into `Result<T, E>` using `err` for `None` (dual of `Option.fromResult`)."
        <| (
          err:
          self.match {
            Some = std.Result.Ok;
            None = std.Function.const (std.Result.Err err);
          }
        );

      fromResult = std.document "Converts `Result<T, E>` into `Option<T>`, discarding `Err` (dual of `Option.toResult`)." std.Result.toOption;

      First =
        std.document "Left-biased `Option` Reducible (keeps the first `Some`)."
        <| std.define (
          self:
          std.test {
            reducible- = std.test.of' std.Reducible;
            target = self;
            values = [
              std.Option.None
              (std.Option.Some 1)
              (std.Option.Some 2)
            ];
          }
          <| {
            reducible- = std.Reducible;
            empty = std.Option.None;
            combine = std.Option.or;
          }
        );

      Last =
        std.document "Right-biased `Option` Reducible (keeps the last `Some`)."
        <| std.define (
          self:
          std.test {
            reducible- = std.test.of' std.Reducible;
            target = self;
            values = [
              std.Option.None
              (std.Option.Some 1)
              (std.Option.Some 2)
            ];
          }
          <| {
            reducible- = std.Reducible;
            empty = std.Option.None;
            combine =
              right: left:
              right
              |> std.Option.match {
                Some = std.Function.const right;
                None = std.Function.const left;
              };
          }
        );
    }
)
