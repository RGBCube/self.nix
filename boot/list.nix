{ std, ... }:
{
  std.List =
    std.Value.Parameterized (L: L std.Any) (type: std.Value.List { tail = std.Option.Some type; })
    // {
      all = builtins.all;
      any = builtins.any;
      filter = builtins.filter;
      flatMap = builtins.concatMap;
      generate = builtins.genList;
      length = builtins.length;
      map = builtins.map;

      empty = [ ];
      isEmpty = std.cmp.eq std.List.empty;
      pure = x: [ x ];

      head = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.head xs);
      head' = xs: xs |> std.List.head |> std.Option.expect' "List.head': empty list";
      tail = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.tail xs);
      tail' = xs: xs |> std.List.tail |> std.Option.expect' "List.tail': empty list";

      contains = builtins.elem;
      flatten = builtins.concatLists;
      filterMap = f: std.List.flatMap (x: f x |> std.Option.toList);

      fold =
        init: f: xs:
        builtins.seq init (builtins.foldl' f init xs);

      partition =
        pred: xs:
        let
          p = builtins.partition pred xs;
        in
        {
          matched = p.right;
          rest = p.wrong;
        };

      unique = std.List.fold std.List.empty (
        acc: x: if acc |> std.List.contains x then acc else acc ++ [ x ]
      );

      minBy = std.doc "Returns the first minimum element under strict `<` comparator `lt` as `Option`." (
        lt: xs:
        if std.List.isEmpty xs then
          std.Option.None
        else
          std.Option.Some (xs |> std.List.fold (builtins.head xs) (best: x: if lt x best then x else best))
      );
      min = std.doc "Returns the minimum element using `<` as `Option`." (std.List.minBy (a: b: a < b));
    };
}
