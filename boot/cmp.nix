{ std, ... }:
{
  std.cmp =
    std.doc ''
      Pipe-last comparison predicates (`eq`, `ne`, `gt`, `gte`, `lt`, `lte`): `x |> cmp.gt 2` checks `x > 2`.
    ''
    <| std.object (
      { self, std, ... }:
      {
        eq = other: x: x == other;
        lt = bound: x: x < bound;
        ne = other: x: x |> self.eq other |> std.Bool.not;
        gt = bound: x: bound |> self.lt x;
        lte = bound: x: x |> self.gt bound |> std.Bool.not;
        gte = bound: x: x |> self.lt bound |> std.Bool.not;
      }
    );
}
