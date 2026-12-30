{ std }:
std.document ''
  Optional value (`std.Option.Some` or `std.Option.None`, callable as `std.Option T`, `Chainable`, `FallbackEmpty`, `Filterable`, `Traversable`, `First`/`Last` Reducibles).
''
<| std.object (
  self:
  std.test.suite {
    chainable- = (std.metadataOf' std.Chainable).std.test.spec;
    fallbackEmpty- = (std.metadataOf' std.FallbackEmpty).std.test.spec;
    filterable- = (std.metadataOf' std.Filterable).std.test.spec;
    traversable- = (std.metadataOf' std.Traversable).std.test.spec;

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
    bind1 = value: (value |> std.Integer.gt 0) |> std.Bool.thenSome (value |> std.Integer.add 1);
    bind2 = value: self.Some (value |> std.Integer.mul 2);

    cases = {
      sequenceAllSome =
        (
          [
            (self.Some 1)
            (self.Some 2)
          ]
          |> std.List.sequence self
        )
        |> std.test.eq (
          self.Some [
            1
            2
          ]
        );
      sequenceWithNone =
        (
          [
            (self.Some 1)
            self.None
          ]
          |> std.List.sequence self
        )
        |> std.test.eq self.None;
      voidUsesUnit = (self.Some 1 |> self.void) |> std.test.eq (self.Some std.Unit);
      guardUsesUnit = (self.guard true) |> std.test.eq (self.Some std.Unit);
      xorBothSome = (self.Some 1 |> self.xor (self.Some 2)) |> std.test.eq self.None;
      xorOneSome = (self.Some 1 |> self.xor self.None) |> std.test.eq (self.Some 1);
      toResult = (self.None |> self.toResult "err") |> std.test.eq (std.Result.Err "err");
      fromResult = (std.Result.Ok 4 |> self.fromResult) |> std.test.eq (self.Some 4);
      orAlias = (self.None |> self.or (self.Some 5)) |> std.test.eq (self.Some 5);
      anyOf =
        (self.anyOf [
          self.None
          (self.Some 7)
          (self.Some 9)
        ])
        |> std.test.eq (self.Some 7);
      takeIfAndNot =
        (
          (5 |> self.takeIf (value: value > 0)) == self.Some 5
          && ((-1) |> self.takeIf (value: value > 0)) == self.None
          && (5 |> self.takeIfNot (value: value < 0)) == self.Some 5
          && ((-1) |> self.takeIfNot (value: value < 0)) == self.None
        )
        |> std.test.ok;
    };
  }
  <| (
    std.Value.Parameterized (Option: Option std.Any) (
      type:
      std.Function.fix (
        Option:
        std.Value.Variant { inherit (Option) Some None; }
        // {
          None = std.Value.Unit "std.Option.None";
          Some = std.Value.Data "std.Option.Some" type;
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
        default:
        self.match {
          Some = std.Function.id;
          None = std.Function.const default;
        };

      map =
        fn:
        self.match {
          Some = value: self.Some (fn value);
          None = std.Function.const self.None;
        };

      mapOr =
        default: fn:
        self.match {
          Some = fn;
          None = std.Function.const default;
        };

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

      takeIf = std.document "Returns `Some value` if `pred value` is true, else `None`." (
        pred: value: pred value |> std.Bool.thenSome value
      );

      takeIfNot = std.document "Returns `Some value` if `pred value` is false, else `None`." (
        pred: value: pred value |> std.Bool.not |> std.Bool.thenSome value
      );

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

      and =
        other:
        self.match {
          Some = std.Function.const other;
          None = std.Function.const self.None;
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
        <| std.object (
          self:
          std.test.suite {
            reducible- = (std.metadataOf' std.Reducible).std.test.spec;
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
        <| std.object (
          self:
          std.test.suite {
            reducible- = (std.metadataOf' std.Reducible).std.test.spec;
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
)
