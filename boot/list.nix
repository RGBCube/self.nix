{ std, ... }:
{
  std.List = std.object (
    { self, std, ... }:
    {
      all = builtins.all;
      any = builtins.any;
      filter = builtins.filter;
      flatMap = builtins.concatMap;
      generate = builtins.genList;
      length = builtins.length;
      map = builtins.map;

      empty = [ ];
      combine = ys: xs: xs ++ ys;
      append = self.combine;
      isEmpty = std.cmp.eq self.empty;
      pure = x: [ x ];

      head = xs: self.isEmpty xs |> std.Bool.not |> std.Bool.thenSome (builtins.head xs);
      head' = xs: xs |> self.head |> std.Option.expect' "List.head': empty list";
      tail = xs: self.isEmpty xs |> std.Bool.not |> std.Bool.thenSome (builtins.tail xs);
      tail' = xs: xs |> self.tail |> std.Option.expect' "List.tail': empty list";

      contains = builtins.elem;
      flatten = builtins.concatLists;
      filterMap = f: self.flatMap (x: f x |> std.Option.toList);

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

      unique = self.fold self.empty (
        acc: x: (acc |> self.contains x) |> std.Bool.branch acc (acc |> self.append [ x ])
      );

      minBy = std.doc "Returns the first minimum element under strict `<` comparator `lt` as `Option`." (
        lt: xs:
        xs
        |> self.head
        |> std.Option.map (
          first: xs |> self.tail' |> self.fold first (best: x: lt x best |> std.Bool.branch x best)
        )
      );
      min = std.doc "Returns the minimum element using `<` as `Option`." (
        self.minBy (a: b: a |> std.cmp.lt b)
      );
    }
  );
}
