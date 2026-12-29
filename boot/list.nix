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
      sortBy = std.doc "Sorts a list using a strict `<` comparator (`a: b: Bool`)." builtins.sort;

      empty = [ ];
      isEmpty = std.cmp.eq std.List.empty;
      pure = x: [ x ];
      repeat = n: x: std.List.generate (std.Function.const x) (if n > 0 then n else 0);

      head = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.head xs);
      head' = xs: xs |> std.List.head |> std.Option.expect' "List.head': empty list";
      tail = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.tail xs);
      tail' = xs: xs |> std.List.tail |> std.Option.expect' "List.tail': empty list";

      get =
        index: xs:
        (index >= 0 && index < std.List.length xs) |> std.Bool.thenSome (builtins.elemAt xs index);

      contains = builtins.elem;
      intersects = ys: xs: xs |> std.List.any (x: ys |> std.List.contains x);

      enumerate =
        xs:
        std.List.generate (index: {
          inherit index;
          value = builtins.elemAt xs index;
        })
        <| std.List.length xs;

      flatten = builtins.concatLists;
      filterMap = f: std.List.flatMap (x: f x |> std.Option.toList);

      findMap =
        f:
        std.List.fold std.Option.None (acc: x: if acc |> std.Value.lte std.Option.Some then acc else f x);
      find = pred: std.List.findMap (x: pred x |> std.Bool.thenSome x);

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

      reverse =
        xs:
        let
          lastIndex = std.List.length xs - 1;
        in
        std.List.generate (i: builtins.elemAt xs (lastIndex - i)) (lastIndex + 1);

      zip =
        ys: xs:
        let
          n =
            let
              lx = std.List.length xs;
              ly = std.List.length ys;
            in
            if lx < ly then lx else ly;
        in
        std.List.generate (i: {
          fst = builtins.elemAt xs i;
          snd = builtins.elemAt ys i;
        }) n;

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
