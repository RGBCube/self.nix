{ std, ... }:
let
  firstMismatch =
    pred: std.List.fold (-1) (i: x: if i < 0 then if pred x then i - 1 else -i - 1 else i);
in
{
  std.List =
    std.doc ''
      List type (callable as `std.List T`) and pipe-last list operations.
    ''
    <| (
      std.trivial.functor (
        type:
        let
          type' = std.Type.from type;
        in
        std.Type "std.List<${std.Type.describe type'}>" (
          xs: builtins.isList xs && (xs |> std.List.all (std.Type.memberOf type'))
        )
      )
      // std.Type "std.List" builtins.isList
      // {
        all = builtins.all;
        any = builtins.any;
        filter = builtins.filter;
        flatMap = builtins.concatMap;
        generate = builtins.genList;
        length = builtins.length;
        map = builtins.map;
        sortBy = std.doc "Sorts a list using a strict `<` comparator (`a: b: Bool`)." builtins.sort;
        sort = std.doc "Sorts a list in ascending order using `<`." (std.List.sortBy (a: b: a < b));

        empty = [ ];
        isEmpty = std.cmp.eq std.List.empty;
        once = x: [ x ];
        repeat = n: x: std.List.generate (std.trivial.const x) (n |> std.Int.max 0);

        head = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.head xs);
        head' = xs: xs |> std.List.head |> std.Option.expect' "List.head': empty list";

        last = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.elemAt xs (std.List.length xs - 1));
        last' = xs: xs |> std.List.last |> std.Option.expect' "List.last': empty list";

        get =
          index: xs:
          (index >= 0 && index < std.List.length xs) |> std.Bool.thenSome (builtins.elemAt xs index);
        get' =
          index: xs:
          xs |> std.List.get index |> std.Option.expect' "List.get': index ${toString index} out of bounds";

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
          std.List.fold std.Option.None (
            acc: x: if acc |> std.Type.memberOf std.Option.Some then acc else f x
          );
        findMap' =
          f: xs: xs |> std.List.findMap f |> std.Option.expect' "List.findMap': no matching element";

        find = pred: std.List.findMap (x: pred x |> std.Bool.thenSome x);
        find' = pred: xs: xs |> std.List.find pred |> std.Option.expect' "List.find': no matching element";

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

        zipWith =
          f: ys: xs:
          std.List.generate (i: f (builtins.elemAt xs i) (builtins.elemAt ys i)) (
            std.Int.min (std.List.length xs) (std.List.length ys)
          );

        zip = std.List.zipWith (fst: snd: { inherit fst snd; });

        slice =
          start: end: xs:
          let
            lo = start |> std.Int.clamp 0 (std.List.length xs);
            hi = end |> std.Int.clamp lo (std.List.length xs);
          in
          std.List.generate (i: builtins.elemAt xs (lo + i)) (hi - lo);

        take = n: xs: std.List.generate (builtins.elemAt xs) (n |> std.Int.clamp 0 (std.List.length xs));
        drop =
          n: xs:
          let
            len = std.List.length xs;
            k = n |> std.Int.clamp 0 len;
          in
          std.List.generate (i: builtins.elemAt xs (k + i)) (len - k);

        tail = xs: !std.List.isEmpty xs |> std.Bool.thenSome (builtins.tail xs);
        tail' = xs: xs |> std.List.tail |> std.Option.expect' "List.tail': empty list";
        init =
          xs:
          !std.List.isEmpty xs
          |> std.Bool.thenSome (std.List.generate (builtins.elemAt xs) (std.List.length xs - 1));
        init' = xs: xs |> std.List.init |> std.Option.expect' "List.init': empty list";

        takeWhile =
          pred: xs:
          let
            stop = xs |> firstMismatch pred;
          in
          if stop < 0 then xs else xs |> std.List.take stop;

        dropWhile =
          pred: xs:
          let
            stop = xs |> firstMismatch pred;
          in
          if stop < 0 then std.List.empty else xs |> std.List.drop stop;

        range = start: end: std.List.generate (i: start + i) (if end > start then end - start else 0);

        prepend = x: xs: [ x ] ++ xs;
        append = x: xs: xs ++ [ x ];

        update =
          index: f: xs:
          std.List.generate (i: if i == index then f (builtins.elemAt xs i) else builtins.elemAt xs i) (
            std.List.length xs
          );

        update' =
          index: f: xs:
          xs
          |> std.List.update index f
          |> std.trivial.throwIf (
            index < 0 || index >= std.List.length xs
          ) "List.update': index ${toString index} out of bounds";

        groupBy = builtins.groupBy;
        sortByKey =
          std.doc "Sorts a list in ascending order by extracted key (evaluated once per element)."
            (
              key: xs:
              xs
              |> std.List.map (x: [
                (key x)
                x
              ])
              |> std.List.sortBy (a: b: builtins.head a < builtins.head b)
              |> std.List.map (p: builtins.elemAt p 1)
            );

        isSortedBy =
          std.doc
            "Returns whether `xs` is sorted under strict `<` comparator `lt` (no adjacent pair has `lt b a`)."
            (
              lt: xs:
              let
                len = std.List.length xs;
              in
              len <= 1
              || (
                std.List.generate (i: !lt (builtins.elemAt xs (i + 1)) (builtins.elemAt xs i)) (len - 1)
                |> std.List.all std.trivial.id
              )
            );
        isSorted = std.doc "Returns whether `xs` is sorted in ascending order." (
          std.List.isSortedBy (a: b: a < b)
        );
        isSortedByKey = std.doc "Returns whether `xs` is sorted in ascending order by extracted key." (
          key: xs: xs |> std.List.map key |> std.List.isSorted
        );

        minBy = std.doc "Returns the first minimum element under strict `<` comparator `lt` as `Option`." (
          lt: xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            builtins.tail xs
            |> std.List.fold (builtins.head xs) (acc: x: if lt x acc then x else acc)
            |> std.Option.Some
        );
        minBy' = lt: xs: xs |> std.List.minBy lt |> std.Option.expect' "List.minBy': empty list";
        min = std.doc "Returns the minimum element using `<` as `Option`." (std.List.minBy (a: b: a < b));
        min' = xs: xs |> std.List.min |> std.Option.expect' "List.min': empty list";
        minByKey = std.doc "Returns the first element with the minimum extracted key as `Option`." (
          key: xs:
          xs
          |> std.List.map (x: [
            (key x)
            x
          ])
          |> std.List.minBy (a: b: builtins.head a < builtins.head b)
          |> std.Option.map (p: builtins.elemAt p 1)
        );
        minByKey' = key: xs: xs |> std.List.minByKey key |> std.Option.expect' "List.minByKey': empty list";

        maxBy = std.doc "Returns the first maximum element under strict `<` comparator `lt` as `Option`." (
          lt: xs:
          if std.List.isEmpty xs then
            std.Option.None
          else
            builtins.tail xs
            |> std.List.fold (builtins.head xs) (acc: x: if lt acc x then x else acc)
            |> std.Option.Some
        );
        maxBy' = lt: xs: xs |> std.List.maxBy lt |> std.Option.expect' "List.maxBy': empty list";
        max = std.doc "Returns the maximum element using `<` as `Option`." (std.List.maxBy (a: b: a < b));
        max' = xs: xs |> std.List.max |> std.Option.expect' "List.max': empty list";
        maxByKey = std.doc "Returns the first element with the maximum extracted key as `Option`." (
          key: xs:
          xs
          |> std.List.map (x: [
            (key x)
            x
          ])
          |> std.List.maxBy (a: b: builtins.head a < builtins.head b)
          |> std.Option.map (p: builtins.elemAt p 1)
        );
        maxByKey' = key: xs: xs |> std.List.maxByKey key |> std.Option.expect' "List.maxByKey': empty list";

        dedupBy =
          std.doc
            "Removes consecutive duplicate elements where `eq prev cur` is true, keeping the first of each run."
            (
              eq: xs:
              if std.List.isEmpty xs then
                std.List.empty
              else
                (
                  builtins.tail xs
                  |>
                    std.List.fold
                      {
                        prev = builtins.head xs;
                        out = [ (builtins.head xs) ];
                      }
                      (
                        acc: x:
                        if eq acc.prev x then
                          acc
                        else
                          {
                            prev = x;
                            out = acc.out ++ [ x ];
                          }
                      )
                ).out
            );
        dedup = std.doc "Removes consecutive equal elements (`==`), keeping the first of each run." (
          std.List.dedupBy (a: b: a == b)
        );
        dedupByKey =
          std.doc "Removes consecutive elements with equal extracted keys, keeping the first of each run."
            (
              key: xs:
              xs
              |> std.List.map (x: [
                (key x)
                x
              ])
              |> std.List.dedupBy (a: b: builtins.head a == builtins.head b)
              |> std.List.map (p: builtins.elemAt p 1)
            );

        uniqueBy =
          std.doc
            "Removes duplicate elements anywhere in the list where `eq a b` is true, keeping first occurrences."
            (
              eq:
              std.List.fold std.List.empty (acc: x: if acc |> std.List.any (y: eq y x) then acc else acc ++ [ x ])
            );

        uniqueByKey =
          std.doc
            "Removes duplicate elements anywhere in the list with equal extracted keys, keeping first occurrences."
            (
              key: xs:
              (
                xs
                |>
                  std.List.fold
                    {
                      seen = std.List.empty;
                      out = std.List.empty;
                    }
                    (
                      acc: x:
                      let
                        k = key x;
                      in
                      if acc.seen |> std.List.contains k then
                        acc
                      else
                        {
                          seen = acc.seen ++ [ k ];
                          out = acc.out ++ [ x ];
                        }
                    )
              ).out
            );

        count = pred: std.List.fold 0 (c: x: if pred x then c + 1 else c);

        intersperse =
          sep: xs:
          if std.List.length xs <= 1 then
            xs
          else
            builtins.tail (
              xs
              |> std.List.flatMap (x: [
                sep
                x
              ])
            );

        chunk =
          size: xs:
          if size <= 0 then
            std.List.empty
          else
            std.List.generate (i: xs |> std.List.slice (i * size) ((i + 1) * size)) (
              builtins.div (std.List.length xs + size - 1) size
            );

        chunk' =
          size: xs:
          xs |> std.List.chunk size |> std.trivial.throwIf (size <= 0) "List.chunk': size must be > 0";

        window =
          size: xs:
          if size <= 0 || std.List.length xs < size then
            std.List.empty
          else
            std.List.generate (i: xs |> std.List.slice i (i + size)) (std.List.length xs - size + 1);

        window' =
          size: xs:
          xs |> std.List.window size |> std.trivial.throwIf (size <= 0) "List.window': size must be > 0";
      }
    );
}
