{ std, ... }:
{
  std.cmp =
    std.doc ''
      Pipe-last comparison predicates (`eq`, `ne`, `gt`, `gte`, `lt`, `lte`): `x |> cmp.gt 2` checks `x > 2`.
    ''
    <| {
      eq = other: x: x == other;
      ne = other: x: x != other;
      gt = bound: x: x > bound;
      gte = bound: x: x >= bound;
      lt = bound: x: x < bound;
      lte = bound: x: x <= bound;
    };
}
