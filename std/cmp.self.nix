{ self, std, ... }:
std.document ''
  Pipe-last comparison predicates (`eq`, `ne`, `gt`, `gte`, `lt`, `lte`): `x |> cmp.gt 2` checks `x > 2`.
''
<| std.test.suite {
  eq = (3 |> self.eq 3) |> std.test.ok;
  ne = (3 |> self.ne 4) |> std.test.ok;
  gt = (5 |> self.gt 3) |> std.test.ok;
  gte = (3 |> self.gte 3) |> std.test.ok;
  lt = (2 |> self.lt 3) |> std.test.ok;
  lte = (3 |> self.lte 3) |> std.test.ok;
}
<| {
  eq = other: x: x == other;
  lt = bound: x: x < bound;
  ne = other: x: x |> self.eq other |> std.Boolean.not;
  gt = bound: x: bound |> self.lt x;
  lte = bound: x: x |> self.gt bound |> std.Boolean.not;
  gte = bound: x: x |> self.lt bound |> std.Boolean.not;
}
