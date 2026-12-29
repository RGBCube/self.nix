{ std, ... }:
{
  std.cmp = std.object (
    { self, std, ... }:
    std.test.suite {
      eq = (3 |> self.eq 3) |> std.test.ok;
      ne = (3 |> self.ne 4) |> std.test.ok;
      gt = (5 |> self.gt 3) |> std.test.ok;
      gte = (3 |> self.gte 3) |> std.test.ok;
      lt = (2 |> self.lt 3) |> std.test.ok;
      lte = (3 |> self.lte 3) |> std.test.ok;
    }
    <| { }
  );
}
