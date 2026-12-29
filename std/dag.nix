{ std, ... }:
let
  raw = std.Value.Data "std.Dag" std.Any;
  rawNodes = std.Value.unwrap' raw;
  mkNode =
    type:
    std.Function.callable mkNode
    // std.Value.Struct {
      index = std.Value.Basic "int";
      value = type;
      outgoing = std.List (std.Value.Basic "int");
    };
  mkError =
    type:
    std.Function.callable mkError
    // std.Function.fix (
      Error:
      std.Value.Variant { inherit (Error) Cycle Ambiguous; }
      // {
        Cycle = std.Value.Data "std.Dag.Error.Cycle" (std.List type);
        Ambiguous = std.Value.Data "std.Dag.Error.Ambiguous" (std.List type);
      }
    );
  mkDag =
    type:
    std.Function.fix (
      Dag:
      let
        type' = std.Value.from type;
      in
      std.Value.Opaque "std.Dag<${std.Value.describe type'}>" (
        std.Value.Data "std.Dag" (std.List Dag.Node)
      )
      // {
        Node = mkNode type';
        Error = mkError type';

        empty = raw std.List.empty;
        nodes = g: g |> std.Value.check' Dag |> rawNodes;
        values = g: g |> Dag.nodes |> std.List.map ({ value, ... }: value);

        from =
          {
            items,
            hasEdge,
          }:
          let
            indexed = items |> std.List.enumerate;
          in
          indexed
          |> std.List.map (
            { index, value }:
            {
              inherit index value;
              outgoing =
                indexed
                |> std.List.filter (other: other.index != index && hasEdge value other.value)
                |> std.List.map ({ index, ... }: index);
            }
          )
          |> raw;

        successors =
          node: g:
          g |> rawNodes |> std.List.filter (candidate: node.outgoing |> std.List.contains candidate.index);

        reaches =
          start: target: g:
          let
            step =
              visited: frontier:
              if std.List.isEmpty frontier then
                false
              else if frontier |> std.List.any (n: n.index == target.index) then
                true
              else
                let
                  nextVisited = visited ++ (frontier |> std.List.map ({ index, ... }: index));
                in
                step nextVisited (
                  frontier
                  |> std.List.flatMap (n: g |> Dag.successors n)
                  |> std.List.filter (n: !(nextVisited |> std.List.contains n.index))
                );
          in
          step std.List.empty (g |> Dag.successors start);

        sinks =
          g:
          let
            ns = g |> rawNodes;
            indices = ns |> std.List.map ({ index, ... }: index);
          in
          ns |> std.List.filter (u: !(u.outgoing |> std.List.any (j: indices |> std.List.contains j)));

        without =
          node: g:
          g
          |> rawNodes
          |> std.List.filter (u: u.index != node.index)
          |> raw;

        extendEdges =
          extraEdge: g:
          let
            ns = g |> rawNodes;
          in
          ns
          |> std.List.map (
            u:
            u
            // {
              outgoing =
                ns
                |> std.List.filter (
                  v: v.index != u.index && ((u.outgoing |> std.List.contains v.index) || extraEdge u v)
                )
                |> std.List.map ({ index, ... }: index);
            }
          )
          |> raw;

        popSinks =
          keepGoing: g:
          let
            ns = g |> rawNodes;
            sinks = g |> Dag.sinks;
          in
          if std.List.isEmpty ns then
            std.Result.Ok std.List.empty
          else if std.List.isEmpty sinks then
            std.Result.Err (Dag.Error.Cycle (ns |> std.List.map ({ value, ... }: value)))
          else if std.List.length sinks > 1 then
            std.Result.Err (Dag.Error.Ambiguous (sinks |> std.List.map ({ value, ... }: value)))
          else
            let
              top = sinks |> std.List.head';
            in
            if keepGoing top.value then
              g
              |> Dag.without top
              |> Dag.popSinks keepGoing
              |> std.Result.map (rest: [ top.value ] ++ rest)
            else
              std.Result.Ok [ top.value ];
      }
    );
in
{
  std.Dag =
    std.doc ''
      Directed acyclic graph (`std.Dag`, callable as `std.Dag T`, plus `std.Dag.Node` and `std.Dag.Error`).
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
      <| (std.Value.Parameterized (D: D std.Any) mkDag)
    );
}
