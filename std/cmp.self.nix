{ std }:
std.document ''
  Pipe-last comparison predicates (`eq`, `ne`, `gt`, `gte`, `lt`, `lte`): `value |> cmp.gt 2` checks `value > 2`.
''
<| std.object (
  self:
  std.test.suite {
    eq = (3 |> self.eq 3) |> std.test.ok;
    ne = (3 |> self.ne 4) |> std.test.ok;
    gt = (5 |> self.gt 3) |> std.test.ok;
    gte = (3 |> self.gte 3) |> std.test.ok;
    lt = (2 |> self.lt 3) |> std.test.ok;
    lte = (3 |> self.lte 3) |> std.test.ok;
  }
  <| {
    eq = other: value: value == other;
    lt = bound: value: std.__builtins.lessThan value bound;
    ne = other: value: value |> self.eq other |> std.Bool.not;
    gt = bound: value: bound |> self.lt value;
    lte = bound: value: value |> self.gt bound |> std.Bool.not;
    gte = bound: value: value |> self.lt bound |> std.Bool.not;
  }
)
