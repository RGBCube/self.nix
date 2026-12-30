{ std, ... }:
{
  std.Combinable =
    std.doc ''
      Associative binary combination trait (`a |> append b`), deriving `concat1` and `times1`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.spec (
        std.object (
          { self, std, ... }:
          {
            spec- = std.test.Spec;

            cases.std.Combinable = {
              conforms = self.target |> std.test.implements std.Combinable;
              associativity =
                self.values
                |> std.test.forAllTriples "std.Combinable.associativity" (
                  a: b: c:
                  ((a |> self.target.append b) |> self.target.append c)
                  |> std.cmp.eq (a |> self.target.append (b |> self.target.append c))
                );
            };
          }
        )
      )
      <| {
        append = std.Value.abstract std.Callable;

        concat1 =
          xs:
          xs
          |> std.List.head
          |> std.Option.map (h: xs |> std.List.tail' |> std.List.fold h (acc: x: acc |> self.append x));

        times1 =
          n: x:
          (n |> std.Int.lte 1)
          |> std.Bool.branch x (
            std.List.repeat (n |> std.Int.sub 1) x |> std.List.fold x (acc: v: acc |> self.append v)
          );
      }
    );
}
