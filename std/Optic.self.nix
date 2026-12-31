{ std }:
std.document ''
  Profunctor-backed composable optics (`chain`, `pipe`), core constructors (`Iso`, `Lens`, `Prism`, `Affine`, `Traversal`, `Setter`), and common optics (`field`, `path`, `fieldOr`, `optionalField`, `tryField`, `index`, `filtered`, `ofData`, `each`, `eachIndexed`, `indexedTraversal`, `ifiltered`, `reindexed`).
''
<| std.object (
  self:
  std.test.suite {
    isoAddOne = {
      iso- = (std.metadataOf' self.Iso).std.test.spec;
      traversable- = (std.metadataOf' std.Traversable).std.test.spec;
      target = self.Iso (std.Integer.add 1) (std.Integer.sub 1);
      values = [
        (-1)
        0
        5
      ];
      targets = [
        0
        1
        6
      ];
      fn1 = std.Integer.add 1;
      fn2 = std.Integer.mul 2;
    };

    isoComposedAndInverted =
      let
        addOne = self.Iso (std.Integer.add 1) (std.Integer.sub 1);
        negate = self.Iso (number: -number) (number: -number);
        composed = addOne.pipe negate;
      in
      (
        (5 |> composed.to) == (-6)
        && ((-6) |> composed.from) == 5
        && ((-6) |> composed.invert.to) == 5
        && (5 |> composed.invert.from) == (-6)
        && (5 |> addOne.map (std.Integer.mul 2)) == 11
      )
      |> std.test.ok;

    lensNestedField = {
      lens- = (std.metadataOf' self.Lens).std.test.spec;
      traversable- = (std.metadataOf' std.Traversable).std.test.spec;
      target = self.path [
        "server"
        "tls"
        "port"
      ];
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
      parts = [
        80
        443
        8443
      ];
      fn1 = std.Integer.add 1;
      fn2 = std.Integer.mul 2;
    };

    lensOptionalField = {
      lens- = (std.metadataOf' self.Lens).std.test.spec;
      target = self.optionalField "a";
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
        count = self.fieldOr "count" 0;
      in
      (
        ({ } |> count.get) == 0
        && ({ count = 5; } |> count.get) == 5
        && ({ } |> count.map (std.Integer.add 1)) == { count = 1; }
      )
      |> std.test.ok;

    prismOptionSome = {
      prism- = (std.metadataOf' self.Prism).std.test.spec;
      traversable- = (std.metadataOf' std.Traversable).std.test.spec;
      target = self.ofData std.Option.Some;
      values = [
        std.Option.None
        (std.Option.Some 1)
        (std.Option.Some 42)
      ];
      parts = [
        0
        1
        42
      ];
      fn1 = std.Integer.add 1;
      fn2 = std.Integer.mul 2;
    };

    prismNestedOption =
      let
        somePrism = self.ofData std.Option.Some;
      in
      {
        prism- = (std.metadataOf' self.Prism).std.test.spec;
        target = somePrism.pipe somePrism;
        values = [
          std.Option.None
          (std.Option.Some std.Option.None)
          (std.Option.Some (std.Option.Some 7))
        ];
        parts = [
          7
          9
        ];
      };

    prismResultErr =
      let
        errPrism = self.ofData std.Result.Err;
      in
      (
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
      )
      |> std.test.ok;

    affineListIndex = {
      affine- = (std.metadataOf' self.Affine).std.test.spec;
      traversable- = (std.metadataOf' std.Traversable).std.test.spec;
      target = self.index 1;
      values = [
        [ ]
        [ 1 ]
        [
          1
          2
          3
        ]
      ];
      parts = [
        10
        20
      ];
      fn1 = std.Integer.add 1;
      fn2 = std.Integer.mul 2;
    };

    affineTryField = {
      affine- = (std.metadataOf' self.Affine).std.test.spec;
      target = self.tryField "port";
      values = [
        { }
        { host = "localhost"; }
        {
          host = "localhost";
          port = 80;
        }
      ];
      parts = [
        443
        8080
      ];
    };

    affineLensPipePrism = {
      affine- = (std.metadataOf' self.Affine).std.test.spec;
      target = self.chain [
        (self.field "preferences")
        (self.ofData std.Option.Some)
        (self.field "theme")
      ];
      values = [
        { preferences = std.Option.None; }
        { preferences = std.Option.Some { theme = "dark"; }; }
      ];
      parts = [
        "light"
        "solarized"
      ];
    };

    affineFiltered =
      let
        even = self.filtered std.Integer.isEven;
      in
      (
        (4 |> even.tryGet) == std.Option.Some 4
        && (3 |> even.tryGet) == std.Option.None
        && (4 |> even.map (std.Integer.add 1)) == 5
        && (3 |> even.map (std.Integer.add 1)) == 3
      )
      |> std.test.ok;

    traversalNestedScores = {
      traversal- = (std.metadataOf' self.Traversal).std.test.spec;
      target = self.chain [
        (self.field "items")
        (self.each std.List)
        (self.field "score")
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
        itemScores = self.chain [
          (self.field "items")
          (self.each std.List)
          (self.field "score")
        ];
        scored = {
          items = [
            { score = 1; }
            { score = 2; }
            { score = 3; }
          ];
        };
      in
      (
        (scored |> itemScores.toList) == [
          1
          2
          3
        ]
        && (scored |> itemScores.foldReducible std.Integer.Sum) == 6
        && (scored |> itemScores.tryGet) == std.Option.Some 1
        && ({ items = [ ]; } |> itemScores.tryGet) == std.Option.None
        &&
          (scored |> itemScores.set 0 |> itemScores.toList) == [
            0
            0
            0
          ]
      )
      |> std.test.ok;

    setterWriteOnly =
      let
        boxValue = self.chain [
          (self.field "box")
          (self.Setter (transform: record: record // { value = transform record.value; }))
        ];
      in
      (
        ({ box.value = 3; } |> boxValue.map (std.Integer.mul 2)) == {
          box.value = 6;
        }
        && ({ box.value = 3; } |> boxValue.set 9) == { box.value = 9; }
      )
      |> std.test.ok;

    instancesDoNotLeakConstructors =
      let
        fieldA = self.field "a";
      in
      (
        (fieldA |> std.Value.implements self)
        && !(fieldA |> std.Attrs.containsKey "field")
        && !(fieldA |> std.Attrs.containsKey "Lens")
        && !(fieldA |> std.Attrs.containsKey "eachIndexed")
        && !(fieldA ? __functor)
      )
      |> std.test.ok;

    incompatibleOpErrors =
      let
        portLens = self.field "port";
      in
      {
        buildOnLens = std.test.throws (42 |> portLens.build);
        invertOnLens = std.test.throws portLens.invert;
        getOnAffine = std.test.throws (
          [
            1
            2
          ]
          |> (self.index 1).get
        );
        getOnTraversal = std.test.throws (
          [
            1
            2
          ]
          |> (self.each std.List).get
        );
        toListOnSetter = std.test.throws (
          {
            value = 1;
          }
          |> (self.Setter (transform: record: record // { value = transform record.value; })).toList
        );
        itoListOnUnindexed = std.test.throws ({ port = 80; } |> portLens.itoList);
        ifilteredWithoutIndexed = std.test.throws (
          {
            port = 80;
          }
          |> (self.chain [
            portLens
            (self.ifiltered (_: _: true))
          ]).toList
        );
      };

    indexedPlayersBoosted =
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
        boostedScores = self.chain [
          (self.field "players")
          (self.eachIndexed std.List)
          (self.ifiltered (position: player: (position |> std.Integer.gte 5) && (player.stats.score |> std.Integer.lt 100)))
          (self.field "stats")
          (self.field "score")
        ];
        allScores = self.chain [
          (self.field "players")
          (self.each std.List)
          (self.field "stats")
          (self.field "score")
        ];
      in
      (
        (game |> boostedScores.map (std.Integer.mul 2) |> allScores.toList) == [
          12
          84
          101
          42
          99
          120
          100
          14
        ]
        &&
          (game |> boostedScores.itoList) == [
            {
              index = 5;
              value = 60;
            }
            {
              index = 7;
              value = 7;
            }
          ]
      )
      |> std.test.ok;

    indexedZonesAttrs =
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
        arenaXp = self.chain [
          (self.eachIndexed std.Attrs)
          (self.ifiltered (zoneName: _: zoneName |> std.String.startsWith "arena-"))
          (self.field "reward")
          (self.field "xp")
        ];
      in
      (
        (zones |> arenaXp.itoList) == [
          {
            index = "arena-east";
            value = 40;
          }
          {
            index = "arena-west";
            value = 90;
          }
        ]
        &&
          (
            zones
            |> arenaXp.imap (zoneName: xp: if zoneName == "arena-west" then xp + 10 else xp)
            |> arenaXp.toList
          ) == [
            40
            100
          ]
      )
      |> std.test.ok;

    indexedNestedAndReindexed =
      let
        roundScores = [
          [
            5
            8
          ]
          [ 13 ]
        ];
        nested = (self.eachIndexed std.List).pipe (self.eachIndexed std.List);
        labeled = nested.pipe (
          self.reindexed ({ fst, snd }: "${std.Integer.toString fst}:${std.Integer.toString snd}")
        );
      in
      (
        (roundScores |> nested.itoList) == [
          {
            index = {
              fst = 0;
              snd = 0;
            };
            value = 5;
          }
          {
            index = {
              fst = 0;
              snd = 1;
            };
            value = 8;
          }
          {
            index = {
              fst = 1;
              snd = 0;
            };
            value = 13;
          }
        ]
        &&
          (roundScores |> labeled.itoList) == [
            {
              index = "0:0";
              value = 5;
            }
            {
              index = "0:1";
              value = 8;
            }
            {
              index = "1:0";
              value = 13;
            }
          ]
      )
      |> std.test.ok;

    composableLaws =
      let
        deep = {
          a.a.a = 1;
        };
      in
      {
        composable- = (std.metadataOf' std.Composable).std.test.spec;
        target = self;
        values = [
          self.id
          (self.field "a")
        ];
        same =
          left: right:
          (deep |> left.get) == (deep |> right.get) && (deep |> left.set 99) == (deep |> right.set 99);
      };
  }
  <| {
    prototype- = std.object (
      self:
      let
        pushIndex =
          outerIndex: localIndex:
          outerIndex
          |> std.Option.match {
            None = _: std.Option.Some localIndex;
            Some =
              prev:
              std.Option.Some {
                fst = prev;
                snd = localIndex;
              };
          };

        requireIndex =
          caller: index:
          index |> std.Option.expect' "std.Optic.${caller}: requires an indexed optic before it";

        unsupported = operation: requirement: throw "std.Optic: '${operation}' requires ${requirement}";

        adapters = {
          Modify = {
            adapt =
              pre: post: transform: index: whole:
              post (transform index (pre whole));

            first = transform: index: pair: {
              fst = transform index pair.fst;
              inherit (pair) snd;
            };

            left =
              transform: index: result:
              result
              |> std.Result.match {
                Ok = part: std.Result.Ok (transform index part);
                Err = unmatched: std.Result.Err unmatched;
              };

            traverse =
              traversable: transform: index: container:
              container |> traversable.map (transform index);

            itraverse =
              itraverseFn: transform: outerIndex: container:
              itraverseFn std.Id (
                localIndex: element: transform (pushIndex outerIndex localIndex) element
              ) container;

            ifilter =
              pred: transform: index: whole:
              let
                curr = requireIndex "ifiltered" index;
              in
              pred curr whole |> std.Bool.branch (transform index whole) whole |> std.seq curr;

            reindex =
              mapper: transform: index: whole:
              let
                curr = requireIndex "reindexed" index;
              in
              transform (std.Option.Some (mapper curr)) whole |> std.seq curr;

            setOnly =
              mapper: transform: index: whole:
              whole |> mapper (transform index);
          };

          Star = applicable: {
            adapt =
              pre: post: transform: index: whole:
              transform index (pre whole) |> applicable.map post;

            first =
              transform: index: pair:
              transform index pair.fst
              |> applicable.map (updated: {
                fst = updated;
                inherit (pair) snd;
              });

            left =
              transform: index: result:
              result
              |> std.Result.match {
                Ok = part: transform index part |> applicable.map std.Result.Ok;
                Err = unmatched: applicable.pure (std.Result.Err unmatched);
              };

            traverse =
              traversable: transform: index: container:
              container |> traversable.traverse applicable (transform index);

            itraverse =
              itraverseFn: transform: outerIndex: container:
              itraverseFn applicable (
                localIndex: element: transform (pushIndex outerIndex localIndex) element
              ) container;

            ifilter =
              pred: transform: index: whole:
              let
                curr = requireIndex "ifiltered" index;
              in
              pred curr whole |> std.Bool.branch (transform index whole) (applicable.pure whole) |> std.seq curr;

            reindex =
              mapper: transform: index: whole:
              let
                curr = requireIndex "reindexed" index;
              in
              transform (std.Option.Some (mapper curr)) whole |> std.seq curr;

            setOnly =
              _: _: _: _:
              unsupported "traverse" "a readable optic (not a write-only Setter)";
          };

          Forget =
            reducible:
            let
              constant = std.Const reducible;
            in
            {
              adapt =
                pre: _: reader: index: whole:
                reader index (pre whole);

              first =
                reader: index: pair:
                reader index pair.fst;

              left =
                reader: index: result:
                result
                |> std.Result.match {
                  Ok = part: reader index part;
                  Err = _: reducible.empty;
                };

              traverse =
                traversable: reader: index: container:
                container |> traversable.foldMap reducible (reader index);

              itraverse =
                itraverseFn: reader: outerIndex: container:
                itraverseFn constant (
                  localIndex: element: reader (pushIndex outerIndex localIndex) element
                ) container;

              ifilter =
                pred: reader: index: whole:
                let
                  curr = requireIndex "ifiltered" index;
                in
                pred curr whole |> std.Bool.branch (reader index whole) reducible.empty |> std.seq curr;

              reindex =
                mapper: reader: index: whole:
                let
                  curr = requireIndex "reindexed" index;
                in
                reader (std.Option.Some (mapper curr)) whole |> std.seq curr;

              setOnly =
                _: _: _: _:
                unsupported "fold/read" "a readable optic (not a write-only Setter)";
            };

          Get = {
            adapt =
              pre: _: getter: whole:
              getter (pre whole);
            first = getter: pair: getter pair.fst;
            left = _: _: unsupported "get" "a Lens or Iso (use 'tryGet' or 'toList')";
            traverse =
              _: _: _:
              unsupported "get" "a Lens or Iso (use 'tryGet' or 'toList')";
            itraverse =
              _: _: _:
              unsupported "get" "a Lens or Iso (use 'tryGet' or 'toList')";
            ifilter =
              _: _: _:
              unsupported "get" "a Lens or Iso (use 'tryGet' or 'toList')";
            reindex = _: getter: getter;
            setOnly =
              _: _: _:
              unsupported "get" "a Lens or Iso (not a write-only Setter)";
          };

          Build = {
            adapt =
              _: post: built:
              post built;
            left = built: std.Result.Ok built;
            first = _: unsupported "build" "a Prism or Iso";
            traverse = _: _: unsupported "build" "a Prism or Iso";
            itraverse = _: _: unsupported "build" "a Prism or Iso";
            ifilter = _: _: unsupported "build" "a Prism or Iso";
            reindex = _: built: built;
            setOnly = _: _: unsupported "build" "a Prism or Iso";
          };

          Exchange = {
            adapt =
              pre: post: exchange:
              {
                to = source: exchange.to (pre source);
                from = value: post (exchange.from value);
              }
              |> std.seq exchange;
            first = _: unsupported "invert" "an Iso";
            left = _: unsupported "invert" "an Iso";
            traverse = _: _: unsupported "invert" "an Iso";
            itraverse = _: _: unsupported "invert" "an Iso";
            ifilter = _: _: unsupported "invert" "an Iso";
            reindex = _: exchange: exchange;
            setOnly = _: _: unsupported "invert" "an Iso";
          };
        };
      in
      {
        composable- = std.Composable;
        traversable- = std.Traversable;

        run = std.Value.abstract std.Function;

        pipe =
          inner:
          std.evaluate {
            optic- = std.Optic.prototype-;
            run = next: adapter: self.run (inner.run next) adapter;
          };

        id = std.atom std.Optic.id;

        # Total / Iso / Prism operations
        get = whole: whole |> self.run (_: std.Function.id) adapters.Get;
        to = self.get;

        build = part: self.run (_: part) adapters.Build;
        from = self.build;

        invert = std.atom (
          let
            runner =
              self.run
              |> std.throwIfNot (self.run |> std.Value.lte std.Function) "std.Optic.invert: abstract optic has no 'run' implementation";
            exchanged = runner (_: {
              to = std.Function.id;
              from = std.Function.id;
            }) adapters.Exchange;
          in
          std.evaluate {
            optic- = std.Optic.prototype-;
            run = inner: adapter: adapter.adapt exchanged.from exchanged.to (inner adapter);
          }
          |> std.seq exchanged
        );

        # Unindexed update / read / traverse operations
        map = transform: whole: self.run (_: _: transform) adapters.Modify std.Option.None whole;
        set = value: self.map (std.Function.const value);

        foldMap =
          reducible: transform: whole:
          self.run (_: _: transform) (adapters.Forget reducible) std.Option.None whole;

        toList = self.foldMap std.List std.List.pure;
        tryGet = self.foldMap std.Option.First std.Option.Some;
        fold =
          init: reducer: whole:
          whole |> self.toList |> std.List.fold init reducer;

        traverse =
          applicable: transform: whole:
          self.run (_: _: transform) (adapters.Star applicable) std.Option.None whole;

        # Indexed update / read / traverse operations
        imap =
          transform: whole:
          self.run (
            _: index:
            let
              curr = requireIndex "imap" index;
            in
            transform curr |> std.seq curr
          ) adapters.Modify std.Option.None whole;
        iset = transform: self.imap (index: _: transform index);

        ifoldMap =
          reducible: transform: whole:
          self.run (
            _: index:
            let
              curr = requireIndex "ifoldMap" index;
            in
            transform curr |> std.seq curr
          ) (adapters.Forget reducible) std.Option.None whole;

        itoList = self.ifoldMap std.List (index: value: [ { inherit index value; } ]);
        itryGet = self.ifoldMap std.Option.First (index: value: std.Option.Some { inherit index value; });
        ifold =
          init: reducer: whole:
          whole |> self.itoList |> std.List.fold init (acc: { index, value }: reducer acc index value);

        itraverse =
          applicable: transform: whole:
          self.run (
            _: index:
            let
              curr = requireIndex "itraverse" index;
            in
            transform curr |> std.seq curr
          ) (adapters.Star applicable) std.Option.None whole;
      }
    );

    # Core optic constructors (each carries its own `std.test.spec`)
    Iso =
      std.document "Constructs an `Iso` (`to: from: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            targets = std.Value.abstract std.List;

            cases.std.Optic.Iso = {
              conforms = target |> std.test.implements std.Optic;
              fromTo =
                self.values
                |> std.test.forAll "std.Optic.Iso.fromTo" (source: (source |> target.to |> target.from) == source);
              toFrom =
                self.targets
                |> std.test.forAll "std.Optic.Iso.toFrom" (value: (value |> target.from |> target.to) == value);
            };
          }
        )
      )
      <| std.callable (
        to: from:
        std.evaluate {
          optic- = self.prototype-;
          run = inner: adapter: adapter.adapt to from (inner adapter);
        }
      );

    Lens =
      std.document "Constructs a `Lens` (`get: set: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Optic.Lens = {
              conforms = target |> std.test.implements std.Optic;
              getSet =
                self.values
                |> std.test.forAll "std.Optic.Lens.getSet" (
                  whole: self.parts |> std.List.all (part: (whole |> target.set part |> target.get) == part)
                );
              setGet =
                self.values
                |> std.test.forAll "std.Optic.Lens.setGet" (
                  whole: (whole |> target.set (whole |> target.get)) == whole
                );
              setSet =
                self.values
                |> std.test.forAll "std.Optic.Lens.setSet" (
                  whole:
                  self.parts
                  |> std.List.product self.parts
                  |> std.List.all (
                    { fst, snd }: (whole |> target.set fst |> target.set snd) == (whole |> target.set snd)
                  )
                );
            };
          }
        )
      )
      <| std.callable (
        get: set:
        std.evaluate {
          optic- = self.prototype-;
          run =
            inner: adapter:
            adapter.adapt (whole: {
              fst = whole |> get;
              snd = whole;
            }) (pair: pair.snd |> set pair.fst) (adapter.first (inner adapter));
        }
      );

    Prism =
      std.document "Constructs a `Prism` (`tryGet: build: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Optic.Prism = {
              conforms = target |> std.test.implements std.Optic;
              tryGetBuild =
                self.parts
                |> std.test.forAll "std.Optic.Prism.tryGetBuild" (
                  part: (part |> target.build |> target.tryGet) == std.Option.Some part
                );
              buildTryGet =
                self.values
                |> std.test.forAll "std.Optic.Prism.buildTryGet" (
                  whole: whole |> target.tryGet |> std.Option.all (part: (part |> target.build) == whole)
                );
            };
          }
        )
      )
      <| std.callable (
        tryGet: build:
        std.evaluate {
          optic- = self.prototype-;
          run =
            inner: adapter:
            adapter.adapt
              (
                whole:
                whole
                |> tryGet
                |> std.Option.match {
                  Some = std.Result.Ok;
                  None = _: std.Result.Err whole;
                }
              )
              (std.Result.match {
                Ok = build;
                Err = std.Function.id;
              })
              (adapter.left (inner adapter));
        }
      );

    Affine =
      std.document "Constructs an `Affine` (`tryGet: set: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Optic.Affine = {
              conforms = target |> std.test.implements std.Optic;
              getSet =
                self.values
                |> std.test.forAll "std.Optic.Affine.getSet" (
                  whole:
                  self.parts
                  |> std.List.all (
                    part:
                    whole
                    |> target.tryGet
                    |> std.Option.match {
                      Some = _: (whole |> target.set part |> target.tryGet) == std.Option.Some part;
                      None = _: (whole |> target.set part) == whole;
                    }
                  )
                );
              setGet =
                self.values
                |> std.test.forAll "std.Optic.Affine.setGet" (
                  whole: whole |> target.tryGet |> std.Option.all (part: (whole |> target.set part) == whole)
                );
              setSet =
                self.values
                |> std.test.forAll "std.Optic.Affine.setSet" (
                  whole:
                  self.parts
                  |> std.List.product self.parts
                  |> std.List.all (
                    { fst, snd }: (whole |> target.set fst |> target.set snd) == (whole |> target.set snd)
                  )
                );
            };
          }
        )
      )
      <| std.callable (
        tryGet: set:
        std.evaluate {
          optic- = self.prototype-;
          run =
            inner: adapter:
            adapter.adapt
              (
                whole:
                whole
                |> tryGet
                |> std.Option.match {
                  Some =
                    part:
                    std.Result.Ok {
                      fst = part;
                      snd = whole;
                    };
                  None = _: std.Result.Err whole;
                }
              )
              (std.Result.match {
                Ok = std.Function.id;
                Err = std.Function.id;
              })
              (
                adapter.left (
                  adapter.adapt std.Function.id (pair: pair.snd |> set pair.fst) (adapter.first (inner adapter))
                )
              );
        }
      );

    Traversal =
      std.document "Constructs a `Traversal` from a `std.Traversable` (`traversable: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            traversable- = (std.metadataOf' std.Traversable).std.test.spec;

            cases.std.Optic.Traversal = {
              conforms = target |> std.test.implements std.Optic;
            };
          }
        )
      )
      <| std.callable (
        traversable:
        std.evaluate {
          optic- = self.prototype-;
          run = inner: adapter: adapter.traverse traversable (inner adapter);
        }
      );

    Setter =
      std.document "Constructs a write-only `Setter` (`mapper: Optic`)."
      <| std.test.spec (
        std.object (
          self:
          let
            inherit (self) target;
          in
          {
            producer- = (std.metadataOf' std.Producer).std.test.spec;

            cases.std.Optic.Setter = {
              conforms = target |> std.test.implements std.Optic;
            };
          }
        )
      )
      <| std.callable (
        mapper:
        std.evaluate {
          optic- = self.prototype-;
          run = inner: adapter: adapter.setOnly mapper (inner adapter);
        }
      );

    each = self.Traversal;

    eachIndexed =
      indexedTraversable:
      std.evaluate {
        optic- = self.prototype-;
        run = inner: adapter: adapter.itraverse indexedTraversable.itraverse (inner adapter);
      };

    indexedTraversal =
      itraverseFn:
      std.evaluate {
        optic- = self.prototype-;
        run = inner: adapter: adapter.itraverse itraverseFn (inner adapter);
      };

    # Common optics
    id =
      std.document "Identity `Iso` (`to = id`, `from = id`)."
      <| {
        optic- = self.prototype-;
        run = inner: adapter: inner adapter;
      };

    field = key: self.Lens (record: record.${key}) (value: record: record // { ${key} = value; });
    path = keys: keys |> std.List.map self.field |> self.chain;

    fieldOr =
      key: default:
      self.Lens (record: record |> std.Attrs.get key |> std.Option.unwrapOr default) (
        std.Attrs.upsert key
      );

    optionalField =
      key:
      self.Lens (std.Attrs.get key) (
        option: record:
        option
        |> std.Option.match {
          Some = value: record |> std.Attrs.upsert key value;
          None = std.Function.const (record |> std.Attrs.remove key);
        }
      );

    tryField =
      key:
      self.Affine (std.Attrs.get key) (
        value: record:
        (record |> std.Attrs.containsKey key)
        |> std.Bool.branch (record |> std.Attrs.upsert key value) record
      );

    index =
      position:
      self.Affine (std.List.get position) (value: std.List.update position (std.Function.const value));

    filtered =
      pred:
      self.Affine (std.Option.takeIf pred) (value: whole: pred whole |> std.Bool.branch value whole);

    ofData = constructor: self.Prism (std.Value.unwrap constructor) constructor;

    ifiltered =
      pred:
      std.evaluate {
        optic- = self.prototype-;
        run = inner: adapter: adapter.ifilter pred (inner adapter);
      };

    reindexed =
      mapper:
      std.evaluate {
        optic- = self.prototype-;
        run = inner: adapter: adapter.reindex mapper (inner adapter);
      };
  }
)
