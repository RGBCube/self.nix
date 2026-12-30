{ std, ... }:
{
  std.Predicate =
    std.doc ''
      First-class predicates (`a -> Bool`): forms a `Consumer` (`mapInput`) and a pointwise Boolean algebra (`always`/`never`/`and`/`or`/`not`, with `All`/`Any` Reducibles).
    ''
    <| std.object (
      { self, std, ... }:
      let
        isPositive = n: n > 0;
        isEven = std.Int.isEven;
      in
      std.test.suite {
        consumer- = std.test.specOf std.Consumer;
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
        f = x: x + 1;
        g = x: x * 2;

        cases = {
          adaptInput =
            let
              hasPositiveAge = isPositive |> self.mapInput (u: u.age);
            in
            (hasPositiveAge { age = 5; } && !hasPositiveAge { age = 0; }) |> std.test.ok;
          andOrNot =
            let
              posEven = isPositive |> self.and isEven;
              posOrEven = isPositive |> self.or isEven;
              nonPos = self.not isPositive;
            in
            (
              posEven 4
              && !posEven 3
              && !posEven (-2)
              && posOrEven (-2)
              && posOrEven 3
              && !posOrEven (-3)
              && nonPos 0
              && !nonPos 1
            )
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
            (both 2 && !both 3 && either (-2) && !either (-3)) |> std.test.ok;
        };
      }
      <| {
        consumer- = std.Consumer;

        always = std.Function.const true;
        never = std.Function.const false;

        not = p: x: p x |> std.Bool.not;
        and =
          p2: p1: x:
          p1 x |> std.Bool.and (p2 x);
        or =
          p2: p1: x:
          p1 x |> std.Bool.or (p2 x);

        mapInput =
          f: p: x:
          p (f x);

        All =
          std.doc "Conjunction Reducible on predicates (`empty = always`, `combine = and`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.always;
              combine = self.and;
            }
          );

        Any =
          std.doc "Disjunction Reducible on predicates (`empty = never`, `combine = or`)."
          <| std.object (
            { std, ... }:
            {
              reducible- = std.Reducible;
              empty = self.never;
              combine = self.or;
            }
          );
      }
    );
}
