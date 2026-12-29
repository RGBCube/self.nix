{ std, ... }:
let
  raw = std.Type.Data "std.Dag" std.Any;
  rawNodes = std.Type.unwrap' raw;
  Node = std.Type.Generic (Node: Node std.Any) (
    type:
    std.Type.Struct {
      index = std.Type.Basic "int";
      value = type;
      outgoing = std.List (std.Type.Basic "int");
    }
  );
  Error = std.Type.Generic (Error: Error std.Any) (
    type:
    std.trivial.fix (
      Error:
      std.Type.Variant { inherit (Error) Cycle Ambiguous; }
      // {
        Cycle = std.Type.Data "std.Dag.Error.Cycle" (std.List type);
        Ambiguous = std.Type.Data "std.Dag.Error.Ambiguous" (std.List type);
      }
    )
  );
  mkDag =
    type:
    std.trivial.fix (
      Dag:
      let
        type' = std.Type.from type;
      in
      std.Type.opaque "std.Dag<${std.Type.describe type'}>" (std.Type.Data "std.Dag" (std.List Dag.Node))
      // {
        Node = Node type';
        Error = Error type';

        empty = raw std.List.empty;
        nodes = g: g |> std.Type.check' Dag |> rawNodes;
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
  std.Dag = {
    type- = mkDag std.Any;
    __functor = self: type: self // mkDag type;
  };
}
