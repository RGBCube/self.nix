{ std, ... }:
{
  std.Dag =
    std.doc ''
      Directed acyclic graph (`std.Dag`, callable as `std.Dag T`, plus `std.Dag.Node` and `std.Dag.Error`) used for DAG slot ordering.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        subtyping = (self std.String) |> std.test.fits self;
        notSubtyping = (self std.Int) |> std.test.notFits (self std.String);
        popSinksLinear =
          let
            g = self.from {
              items = [
                "a"
                "b"
                "c"
              ];
              hasEdge = u: v: (u == "a" && v == "b") || (u == "b" && v == "c");
            };
          in
          (g |> self.popSinks (std.Function.const true))
          |> std.test.eq (
            std.Result.Ok [
              "c"
              "b"
              "a"
            ]
          );
        detectsCycle =
          let
            g = self.from {
              items = [
                "a"
                "b"
              ];
              hasEdge = u: v: u != v;
            };
          in
          (g |> self.popSinks (std.Function.const true))
          |> std.test.fits (std.Result.Err (self std.String).Error.Cycle);
        detectsAmbiguity =
          let
            g = self.from {
              items = [
                "a"
                "b"
              ];
              hasEdge = _: _: false;
            };
          in
          (g |> self.popSinks (std.Function.const true))
          |> std.test.fits (std.Result.Err (self std.String).Error.Ambiguous);
      }
      <| { }
    );
}
