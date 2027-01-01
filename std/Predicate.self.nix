{ std }:
std.document ''
  First-class predicates (`value -> Bool`): forms a `Consumer` (`mapInput`) and a pointwise Bool algebra (`always`/`never`/`and`/`or`/`not`, with `All`/`Any` Reducibles).
''
<| std.define (
  self:
  std.test (
    let
      isPositive = std.Integer.gt 0;
      isEven = std.Integer.isEven;
    in
    {
      consumer- = std.test.of' std.Consumer;
      target = self;
      values = [
        isPositive
        isEven
        self.always
        self.never
      ];
      inputs = [
        (-2)
        0
        1
        2
        3
        4
      ];
      fn1 = std.Integer.add 1;
      fn2 = std.Integer.mul 2;

      cases = {
        adaptInput =
          let
            hasPositiveAge = isPositive |> self.mapInput (user: user.age);
          in
          hasPositiveAge { age = 5; } && !hasPositiveAge { age = 0; } |> std.test.ok;
        andOrNot =
          let
            posEven = isPositive |> self.and isEven;
            posOrEven = isPositive |> self.or isEven;
            nonPos = self.not isPositive;
          in
          posEven 4
          && !posEven 3
          && !posEven (-2)
          && posOrEven (-2)
          && posOrEven 3
          && !posOrEven (-3)
          && nonPos 0
          && !nonPos 1
          |> std.test.ok;
        allAny =
          let
            both = self.All.concat [
              isPositive
              isEven
            ];
            either = self.Any.concat [
              isPositive
              isEven
            ];
          in
          both 2 && !both 3 && either (-2) && !either (-3) |> std.test.ok;
      };
    }
  )
  <| {
    consumer- = std.Consumer;

    always = std.Function.const true;
    never = std.Function.const false;

    not = pred: value: pred value |> std.Bool.not;
    and =
      right: left: value:
      left value |> std.Bool.and (right value);
    or =
      right: left: value:
      left value |> std.Bool.or (right value);

    mapInput =
      fn: pred: value:
      pred (fn value);

    All =
      std.document "Conjunction Reducible on predicates (`empty = always`, `combine = and`)."
      <| {
        reducible- = std.Reducible;
        empty = self.always;
        combine = self.and;
      };

    Any =
      std.document "Disjunction Reducible on predicates (`empty = never`, `combine = or`)."
      <| {
        reducible- = std.Reducible;
        empty = self.never;
        combine = self.or;
      };
  }
)
