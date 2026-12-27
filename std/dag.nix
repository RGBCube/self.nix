{ std, ... }:
let
  raw = std.Type.Data "std.Dag" std.Any;
  rawNodes = std.Type.unwrap' raw;
  nodeSchema = type: {
    index = std.Int;
    value = type;
    outgoing = std.List std.Int;
  };
  dagOf =
    type:
    let
      type' = std.Type.from type;
      nodeList = std.List (std.Dag.Node type');
    in
    std.Type "std.Dag<${std.Type.describe type'}>" (
      value: (value |> std.Type.memberOf raw) && (value |> rawNodes |> std.Type.memberOf nodeList)
    );
in
{
  std.Dag =
    std.doc ''
      Directed acyclic graph (`std.Dag`, callable as `std.Dag T`, plus `std.Dag.Node` and `std.Dag.Error`) used for DAG slot ordering.
    ''
    <| (
      std.trivial.functor dagOf
      // std.Type "std.Dag" (
        value:
        (value |> std.Type.memberOf raw) && (value |> rawNodes |> std.Type.memberOf (std.List std.Dag.Node))
      )
      // {
        Node =
          std.doc "Node record type (`{ index: Int; value: T; outgoing: List<Int> }`, callable as `std.Dag.Node T`)."
          <| (
            std.trivial.functor (type: std.Type.Struct (nodeSchema type))
            // std.Type.Struct (nodeSchema std.Any)
          );

        Error =
          std.doc "DAG resolution error variant (`Cycle` | `Ambiguous`, callable as `std.Dag.Error T`)."
          <| (
            std.trivial.functor (
              type:
              std.Type.Variant {
                Cycle = std.Dag.Error.Cycle (std.List type);
                Ambiguous = std.Dag.Error.Ambiguous (std.List type);
              }
            )
            // std.Type.Variant {
              inherit (std.Dag.Error) Cycle Ambiguous;
            }
            // {
              Cycle = std.Type.Data "std.Dag.Error.Cycle" (std.List std.Any);
              Ambiguous = std.Type.Data "std.Dag.Error.Ambiguous" (std.List std.Any);
            }
          );

        empty = raw std.List.empty;

        nodes = g: g |> std.Type.check' std.Dag |> rawNodes;
        values = g: g |> std.Dag.nodes |> std.List.map ({ value, ... }: value);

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
                  |> std.List.flatMap (n: g |> std.Dag.successors n)
                  |> std.List.filter (n: !(nextVisited |> std.List.contains n.index))
                );
          in
          step std.List.empty (g |> std.Dag.successors start);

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
            sinks = g |> std.Dag.sinks;
          in
          if std.List.isEmpty ns then
            std.Result.Ok std.List.empty
          else if std.List.isEmpty sinks then
            std.Result.Err (std.Dag.Error.Cycle (ns |> std.List.map ({ value, ... }: value)))
          else if std.List.length sinks > 1 then
            std.Result.Err (std.Dag.Error.Ambiguous (sinks |> std.List.map ({ value, ... }: value)))
          else
            let
              top = sinks |> std.List.head';
            in
            if keepGoing top.value then
              g
              |> std.Dag.without top
              |> std.Dag.popSinks keepGoing
              |> std.Result.map (rest: [ top.value ] ++ rest)
            else
              std.Result.Ok [ top.value ];
      }
    );
}
