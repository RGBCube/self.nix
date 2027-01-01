{ std }:
let
  inherit (std) Optic;
  words = std.String.words;
  nums = text: text |> std.String.words |> std.List.map std.Integer.parse';
in
std.test {
  isoAddOne = {
    iso- = std.test.of' Optic.Iso;
    traversable- = std.test.of' std.Traversable;
    target = Optic.Iso (std.Integer.add 1) (std.Integer.sub 1);
    values = nums "-1 0 5";
    targets = nums "0 1 6";
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
  };

  isoComposedAndInverted =
    let
      addOne = Optic.Iso (std.Integer.add 1) (std.Integer.sub 1);
      negate = Optic.Iso (number: -number) (number: -number);
      composed = addOne.pipe negate;
    in
    (5 |> composed.to) == -6
    && (-6 |> composed.from) == 5
    && (-6 |> composed.invert.to) == 5
    && (5 |> composed.invert.from) == -6
    && (5 |> addOne.map (std.Integer.mul 2)) == 11
    |> std.test.ok;

  lensNestedField = {
    lens- = std.test.of' Optic.Lens;
    traversable- = std.test.of' std.Traversable;
    target = Optic.path' (words "server tls port");
    values = [
      {
        server = {
          host = "localhost";
          tls = {
            port = 443;
            strict = true;
          };
        };
      }
    ];
    parts = nums "80 443 8443";
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
  };

  lensOptionalField = {
    lens- = std.test.of' Optic.Lens;
    target = Optic.optionalField "a";
    values = [
      { }
      { a = 1; }
      {
        a = 1;
        b = 2;
      }
    ];
    parts = [
      std.Option.None
      (std.Option.Some 1)
      (std.Option.Some 9)
    ];
  };

  lensFieldOr =
    let
      count = Optic.fieldOr "count" 0;
    in
    ({ } |> count.get') == 0
    && ({ count = 5; } |> count.get') == 5
    && ({ } |> count.map (std.Integer.add 1)) == { count = 1; }
    |> std.test.ok;

  prismOptionSome = {
    prism- = std.test.of' Optic.Prism;
    traversable- = std.test.of' std.Traversable;
    target = Optic.data std.Option.Some;
    values = [
      std.Option.None
      (std.Option.Some 1)
      (std.Option.Some 42)
    ];
    parts = nums "0 1 42";
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
  };

  prismNestedOption =
    let
      somePrism = Optic.data std.Option.Some;
    in
    {
      prism- = std.test.of' Optic.Prism;
      target = somePrism.pipe somePrism;
      values = [
        std.Option.None
        (std.Option.Some std.Option.None)
        (std.Option.Some (std.Option.Some 7))
      ];
      parts = nums "7 9";
    };

  prismResultErr =
    let
      errPrism = Optic.data std.Result.Err;
    in
    (std.Result.Err "bad" |> errPrism.map std.String.toUpper) == std.Result.Err "BAD"
    && (std.Result.Ok 5 |> errPrism.map std.String.toUpper) == std.Result.Ok 5
    && (std.Result.Err "bad" |> errPrism.toList) == [ "bad" ]
    && (std.Result.Ok 5 |> errPrism.toList) == [ ]
    &&
      (std.Result.Err "bad" |> errPrism.traverse std.Option (error: std.Option.Some "${error}!"))
      == std.Option.Some (std.Result.Err "bad!")
    &&
      (std.Result.Ok 5 |> errPrism.traverse std.Option (error: std.Option.Some "${error}!"))
      == std.Option.Some (std.Result.Ok 5)
    |> std.test.ok;

  affineListIndex = {
    affine- = std.test.of' Optic.Affine;
    traversable- = std.test.of' std.Traversable;
    target = Optic.index 1;
    values = [
      [ ]
      [ 1 ]
      (nums "1 2 3")
    ];
    parts = nums "10 20";
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
  };

  affineField = {
    affine- = std.test.of' Optic.Affine;
    target = Optic.field "port";
    values = [
      { }
      { host = "localhost"; }
      {
        host = "localhost";
        port = 80;
      }
    ];
    parts = nums "443 8080";
  };

  affinePath = {
    affine- = std.test.of' Optic.Affine;
    target = Optic.path (words "server port");
    values = [
      { }
      { server = { }; }
      { server.port = 80; }
    ];
    parts = nums "443 8080";
  };

  affineLensPipePrism = {
    affine- = std.test.of' Optic.Affine;
    target = Optic.chain [
      (Optic.field' "preferences")
      (Optic.data std.Option.Some)
      (Optic.field' "theme")
    ];
    values = [
      { preferences = std.Option.None; }
      { preferences = std.Option.Some { theme = "dark"; }; }
    ];
    parts = words "light solarized";
  };

  affineFiltered =
    let
      even = Optic.filtered std.Integer.isEven;
    in
    (4 |> even.get) == std.Option.Some 4
    && (3 |> even.get) == std.Option.None
    && (4 |> even.map (std.Integer.add 1)) == 5
    && (3 |> even.map (std.Integer.add 1)) == 3
    |> std.test.ok;

  traversalNestedScores = {
    traversal- = std.test.of' Optic.Traversal;
    target = Optic.chain [
      (Optic.field' "items")
      (Optic.Traversal std.List)
      (Optic.field' "score")
    ];
    values = [
      { items = [ ]; }
      {
        items = [
          { score = 1; }
          { score = 2; }
          { score = 3; }
        ];
      }
    ];
    fn1 = std.Integer.add 1;
    fn2 = std.Integer.mul 2;
  };

  traversalOps =
    let
      itemScores = Optic.chain [
        (Optic.field' "items")
        (Optic.Traversal std.List)
        (Optic.field' "score")
      ];
      scored = {
        items = [
          { score = 1; }
          { score = 2; }
          { score = 3; }
        ];
      };
    in
    (scored |> itemScores.toList) == nums "1 2 3"
    && (scored |> itemScores.foldReducible std.Integer.Sum) == 6
    && (scored |> itemScores.get) == std.Option.Some 1
    && ({ items = [ ]; } |> itemScores.get) == std.Option.None
    && (scored |> itemScores.set 0 |> itemScores.toList) == nums "0 0 0"
    |> std.test.ok;

  setterWriteOnly =
    let
      boxValue = Optic.chain [
        (Optic.field' "box")
        (Optic.Setter (transform: record: record // { value = transform record.value; }))
      ];
    in
    ({ box.value = 3; } |> boxValue.map (std.Integer.mul 2)) == {
      box.value = 6;
    }
    && ({ box.value = 3; } |> boxValue.set 9) == { box.value = 9; }
    |> std.test.ok;

  instancesDoNotLeakConstructors =
    let
      fieldA = Optic.field' "a";
    in
    (fieldA |> std.Contract.implements Optic)
    && !(fieldA |> std.Attrs.containsKey "field")
    && !(fieldA |> std.Attrs.containsKey "Lens")
    && !(fieldA |> std.Attrs.containsKey "KeyedTraversal")
    && !(fieldA |> std.Contract.lte std.Function)
    |> std.test.ok;

  incompatibleOpErrors =
    let
      portLens = Optic.field' "port";
    in
    {
      buildOnLens = 42 |> portLens.build |> std.test.throws;
      invertOnLens = portLens.invert |> std.test.throws;
      getBangOnAffine = nums "1 2" |> (Optic.index 1).get' |> std.test.throws;
      getBangOnTraversal = nums "1 2" |> (Optic.Traversal std.List).get' |> std.test.throws;
      toListOnSetter =
        {
          value = 1;
        }
        |> (Optic.Setter (transform: record: record // { value = transform record.value; })).toList
        |> std.test.throws;
      toListWithKeyOnUnkeyed = { port = 80; } |> portLens.toListWithKey |> std.test.throws;
      filteredWithKeyWithoutKeyed =
        {
          port = 80;
        }
        |> (Optic.chain [
          portLens
          (Optic.filteredWithKey (_: _: true))
        ]).toList
        |> std.test.throws;
    };

  keyedPlayersBoosted =
    let
      game = {
        players = [
          {
            name = "Ada";
            stats.score = 12;
          }
          {
            name = "Ben";
            stats.score = 84;
          }
          {
            name = "Cy";
            stats.score = 101;
          }
          {
            name = "Di";
            stats.score = 42;
          }
          {
            name = "Eli";
            stats.score = 99;
          }
          {
            name = "Fox";
            stats.score = 60;
          }
          {
            name = "Gia";
            stats.score = 100;
          }
          {
            name = "Hal";
            stats.score = 7;
          }
        ];
      };
      boostedScores = Optic.chain [
        (Optic.field' "players")
        (Optic.KeyedTraversal std.List)
        (Optic.filteredWithKey (
          position: player: (position |> std.Integer.gte 5) && (player.stats.score |> std.Integer.lt 100)
        ))
        (Optic.field' "stats")
        (Optic.field' "score")
      ];
      allScores = Optic.chain [
        (Optic.field' "players")
        (Optic.Traversal std.List)
        (Optic.field' "stats")
        (Optic.field' "score")
      ];
    in
    (game |> boostedScores.map (std.Integer.mul 2) |> allScores.toList)
    == nums "12 84 101 42 99 120 100 14"
    &&
      (game |> boostedScores.toListWithKey) == [
        {
          key = 5;
          value = 60;
        }
        {
          key = 7;
          value = 7;
        }
      ]
    |> std.test.ok;

  keyedZonesAttrs =
    let
      zones = {
        arena-east = {
          threat = 3;
          reward.xp = 40;
        };
        arena-west = {
          threat = 7;
          reward.xp = 90;
        };
        market = {
          threat = 1;
          reward.xp = 10;
        };
      };
      arenaXp = Optic.chain [
        (Optic.KeyedTraversal std.Attrs)
        (Optic.filteredWithKey (zoneName: _: zoneName |> std.String.startsWith "arena-"))
        (Optic.field' "reward")
        (Optic.field' "xp")
      ];
    in
    (zones |> arenaXp.toListWithKey) == [
      {
        key = "arena-east";
        value = 40;
      }
      {
        key = "arena-west";
        value = 90;
      }
    ]
    &&
      (
        zones
        |> arenaXp.mapWithKey (
          zoneName: std.Function.applyIf (zoneName == "arena-west") (std.Integer.add 10)
        )
        |> arenaXp.toList
      ) == nums "40 100"
    |> std.test.ok;

  keyedNestedAndRekeyed =
    let
      roundScores = [
        (nums "5 8")
        [ 13 ]
      ];
      nested = (Optic.KeyedTraversal std.List).pipe (Optic.KeyedTraversal std.List);
      labeled = nested.pipe (
        Optic.rekeyed ({ _0, _1 }: "${std.Integer.display _0}:${std.Integer.display _1}")
      );
    in
    (roundScores |> nested.toListWithKey) == [
      {
        key = std.Tuple.pair 0 0;
        value = 5;
      }
      {
        key = std.Tuple.pair 0 1;
        value = 8;
      }
      {
        key = std.Tuple.pair 1 0;
        value = 13;
      }
    ]
    &&
      (roundScores |> labeled.toListWithKey) == [
        {
          key = "0:0";
          value = 5;
        }
        {
          key = "0:1";
          value = 8;
        }
        {
          key = "1:0";
          value = 13;
        }
      ]
    |> std.test.ok;

  composableLaws =
    let
      deep.a.a.a = 1;
    in
    {
      composable- = std.test.of' std.Composable;
      target = Optic;
      values = [
        Optic.id
        (Optic.field' "a")
      ];
      same =
        left: right:
        (deep |> left.get') == (deep |> right.get') && (deep |> left.set 99) == (deep |> right.set 99);
    };
}
<| { }
