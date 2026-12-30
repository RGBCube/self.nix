{ std, ... }:
{
  std.Steppable =
    std.doc ''
      Discrete steppable trait (`orderable-`): `next` and `prev` (`a -> Option a`), deriving `next'`, `prev'`, `range`, and `rangeUntil`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            S = self.target;
          in
          {
            orderable- = std.test.specOf std.Orderable;

            cases.std.Steppable = {
              conforms = S |> std.test.implements std.Steppable;
              nextPrev =
                self.values
                |> std.test.forAll "std.Steppable.nextPrev" (
                  x: x |> S.next |> std.Option.all (n: (n |> S.prev) |> std.cmp.eq (std.Option.Some x))
                );
              prevNext =
                self.values
                |> std.test.forAll "std.Steppable.prevNext" (
                  x: x |> S.prev |> std.Option.all (p: (p |> S.next) |> std.cmp.eq (std.Option.Some x))
                );
              nextIncreases =
                self.values
                |> std.test.forAll "std.Steppable.nextIncreases" (
                  x: x |> S.next |> std.Option.all (n: x |> S.lt n)
                );
              prevDecreases =
                self.values
                |> std.test.forAll "std.Steppable.prevDecreases" (
                  x: x |> S.prev |> std.Option.all (p: p |> S.lt x)
                );
            };
          }
        )
      )
      <| {
        orderable- = std.Orderable;

        next = std.Value.abstract std.Callable;
        prev = std.Value.abstract std.Callable;

        next' = x: x |> self.next |> std.Option.expect' "Steppable.next': no next element";
        prev' = x: x |> self.prev |> std.Option.expect' "Steppable.prev': no previous element";

        range =
          hi: lo:
          std.List.unfold (
            cur:
            cur
            |> std.Option.filter (x: x |> self.lte hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);

        rangeUntil =
          hi: lo:
          std.List.unfold (
            cur:
            cur
            |> std.Option.filter (x: x |> self.lt hi)
            |> std.Option.map (value: {
              inherit value;
              next = value |> self.next;
            })
          ) (std.Option.Some lo);
      }
    );
}
