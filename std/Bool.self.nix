{ std }:
std.document ''
  Bool contract (`Lattice`, `Bounded`, `Steppable`, `Orderable`, `Displayable`, `Describable`, `All`/`Any` Reducibles) and pipe-last helpers (`branch`, `cond`, `match`, `not`, `and`, `or`, `display`, `describe`, `thenSome`, `thenString`, `thenList`, `thenAttrs`).
''
<| std.define (
  self:
  std.test {
    lattice- = std.test.of' std.Lattice;
    bounded- = std.test.of' std.Bounded;
    steppable- = std.test.of' std.Steppable;
    displayable- = std.test.of' std.Displayable;
    describable- = std.test.of' std.Describable;
    target = self;
    values = [
      false
      true
    ];

    cases = {
      allReducible = {
        reducible- = std.test.of' std.Reducible;
        target = self.All;
        values = [
          false
          true
        ];
      };
      anyReducible = {
        reducible- = std.test.of' std.Reducible;
        target = self.Any;
        values = [
          false
          true
        ];
      };
      displayTrue = true |> self.display |> std.test.eq "true";
      displayFalse = false |> self.display |> std.test.eq "false";
      branchTrue = true |> self.branch "yes" "no" |> std.test.eq "yes";
      branchFalse = false |> self.branch "yes" "no" |> std.test.eq "no";
      condShortCircuits =
        self.cond
          [
            {
              when = false;
              value = throw "unmatched branch value must stay lazy";
            }
            {
              when = true;
              value = "second";
            }
            {
              when = throw "later branch condition must stay lazy";
              value = throw "later branch value must stay lazy";
            }
          ]
          (throw "default must stay lazy")
        |> std.test.eq "second";
      condFallsBackToDefault =
        self.cond
          [
            {
              when = false;
              value = "nope";
            }
          ]
          "fallback"
        |> std.test.eq "fallback";
      matchTrue =
        true
        |> self.match {
          true = "yes";
          false = throw "lazy";
        }
        |> std.test.eq "yes";
      matchFalse =
        false
        |> self.match {
          true = throw "lazy";
          false = "no";
        }
        |> std.test.eq "no";
      andOrXor =
        (true |> self.and false) == false
        && (false |> self.or true) == true
        && (true |> self.xor false) == true
        && (true |> self.xor true) == false
        |> std.test.ok;
      thenStringTrue = true |> self.thenString "hi" |> std.test.eq "hi";
      thenStringFalse = false |> self.thenString "hi" |> std.test.eq "";
      thenSome = true |> self.thenSome 7 |> std.test.eq (std.Option.Some 7);
      thenListTrue = true |> self.thenList [ 7 ] |> std.test.eq [ 7 ];
      thenListFalse = false |> self.thenList [ 7 ] |> std.test.eq std.List.empty;
      thenAttrs = true |> self.thenAttrs { a = 1; } |> std.test.eq { a = 1; };
      stepRange =
        self.minBound
        |> self.rangeInclusive self.maxBound
        |> std.test.eq [
          false
          true
        ];
    };
  }
  <| {
    contract- = std.Contract.Atom "std.Bool";
    lattice- = std.Lattice;
    bounded- = std.Bounded;
    steppable- = std.Steppable;
    displayable- = std.Displayable;
    describable- = std.Describable;

    # Explicitly disambiguate overlapping Lattice/Orderable ops via directed resend:
    eq = self.bounded-.eq;
    gte = self.bounded-.gte;

    branch =
      std.document "Pipe-last conditional (`cond |> Bool.branch consequence alternative`)."
      <| std.alias [
        "ifThenElse"
        "bool"
      ]
      <| (
        consequence: alternative: cond:
        if cond then consequence else alternative
      );
    cond =
      std.document
        "Multi-way short-circuiting conditional: returns `value` of the first `{ when; value; }` branch with `when == true`, or `default` (`std.Bool.cond [ { when = ...; value = ...; } ] default`)."
        (
          branches: default:
          let
            length = std.List.length branches;
          in
          std.Function.fix (
            step: index:
            index == length
            |> self.branch default (
              let
                branch = branches |> std.List.get' index;
              in
              branch.when |> self.branch branch.value (step (index + 1))
            )
          ) 0
        );
    not = self.branch false true;
    display = std.document "Converts a bool to `\"true\"` or `\"false\"` (unlike Nix's `toString`)." (
      self.branch "true" "false"
    );
    describe = self.display;
    thenSome = value: self.branch (std.Option.Some value) std.Option.None;
    thenString = std.alias [ "optionalString" ] <| (text: self.branch text "");
    thenList = std.alias [ "optionals" ] <| (list: self.branch list std.List.empty);
    thenAttrs = std.alias [ "optionalAttrs" ] <| (attrs: self.branch attrs { });

    top = true;
    bottom = false;
    minBound = false;
    maxBound = true;
    next = value: value |> self.not |> self.thenSome true;
    prev = value: value |> self.thenSome false;

    match =
      std.document
        "Exhaustive named-arm conditional (`cond |> std.Bool.match { true = ...; false = ...; }`)."
        ({ true, false }@cases: cond: cond |> self.branch cases."true" cases."false");

    meet = right: left: left |> self.branch right false;
    join = right: left: left |> self.branch true right;
    and = std.document "Bool conjunction (`left |> std.Bool.and right`, alias of `meet`)." (
      right: left: left |> self.meet right
    );
    or = std.document "Bool disjunction (`left |> std.Bool.or right`, alias of `join`)." (
      right: left: left |> self.join right
    );
    xor = std.document "Bool exclusive disjunction (`left |> std.Bool.xor right`)." (
      right: left: left != right
    );
    lte =
      std.alias [ "implies" ]
      <| (right: left: left |> self.not |> self.or right);

    compare =
      other: value:
      value
      |> self.match {
        true =
          other
          |> self.match {
            true = std.Ordering.Equal;
            false = std.Ordering.Greater;
          };
        false =
          other
          |> self.match {
            true = std.Ordering.Less;
            false = std.Ordering.Equal;
          };
      };

    All = std.document "Bool conjunction Reducible (`empty = true`, `combine = &&`)." <| self.Meet;
    Any = std.document "Bool disjunction Reducible (`empty = false`, `combine = ||`)." <| self.Join;
  }
)
