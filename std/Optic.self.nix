{ std }:
std.document ''
  Profunctor-backed composable optics (`chain`, `pipe`), core constructors (`Iso`, `Lens`, `Prism`, `Affine`, `Traversal`, `KeyedTraversal`, `Setter`), and common optics (`field`, `field'`, `path`, `path'`, `fieldOr`, `optionalField`, `index`, `filtered`, `data`, `filteredWithKey`, `rekeyed`).
''
<| std.define (self: {
  prototype- = std.define (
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
              _0 = prev;
              _1 = localIndex;
            };
        };

      withKey =
        caller: key: fn:
        let
          current = key |> std.Option.expect' "std.Optic.${caller}: requires a keyed optic before it";
        in
        fn current |> std.seq current;

      unsupported = operation: requirement: throw "std.Optic: '${operation}' requires ${requirement}";

      adapters.Modify = {
        adapt =
          pre: post: transform: index: whole:
          post (transform index (pre whole));

        first = transform: index: pair: {
          _0 = transform index pair._0;
          inherit (pair) _1;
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

        traverseWithKey =
          traverseWithKeyFn: transform: outerKey: container:
          traverseWithKeyFn std.Id (
            localKey: element: transform (pushIndex outerKey localKey) element
          ) container;

        filterWithKey =
          pred: transform: key: whole:
          withKey "filteredWithKey" key (
            current: pred current whole |> std.Bool.branch (transform key whole) whole
          );

        rekey =
          mapper: transform: key: whole:
          withKey "rekeyed" key (current: transform (std.Option.Some (mapper current)) whole);

        setOnly =
          mapper: transform: index: whole:
          whole |> mapper (transform index);
      };

      adapters.Star = applicable: {
        adapt =
          pre: post: transform: index: whole:
          transform index (pre whole) |> applicable.map post;

        first =
          transform: index: pair:
          transform index pair._0
          |> applicable.map (updated: {
            _0 = updated;
            inherit (pair) _1;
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

        traverseWithKey =
          traverseWithKeyFn: transform: outerKey: container:
          traverseWithKeyFn applicable (
            localKey: element: transform (pushIndex outerKey localKey) element
          ) container;

        filterWithKey =
          pred: transform: key: whole:
          withKey "filteredWithKey" key (
            current: pred current whole |> std.Bool.branch (transform key whole) (applicable.pure whole)
          );

        rekey =
          mapper: transform: key: whole:
          withKey "rekeyed" key (current: transform (std.Option.Some (mapper current)) whole);

        setOnly =
          _: _: _: _:
          unsupported "traverse" "a readable optic (not a write-only Setter)";
      };

      adapters.Forget = reducible: {
        adapt =
          pre: _: reader: index: whole:
          reader index (pre whole);

        first =
          reader: index: pair:
          reader index pair._0;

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

        traverseWithKey =
          traverseWithKeyFn: reader: outerKey: container:
          traverseWithKeyFn (std.Const.withReducible reducible) (
            localKey: element: reader (pushIndex outerKey localKey) element
          ) container;

        filterWithKey =
          pred: reader: key: whole:
          withKey "filteredWithKey" key (
            current: pred current whole |> std.Bool.branch (reader key whole) reducible.empty
          );

        rekey =
          mapper: reader: key: whole:
          withKey "rekeyed" key (current: reader (std.Option.Some (mapper current)) whole);

        setOnly =
          _: _: _: _:
          unsupported "fold/read" "a readable optic (not a write-only Setter)";
      };

      adapters.Get = {
        adapt =
          pre: _: getter: whole:
          getter (pre whole);
        first = getter: pair: getter pair._0;
        left = _: _: unsupported "get'" "a Lens or Iso (use 'get' or 'toList')";
        traverse =
          _: _: _:
          unsupported "get'" "a Lens or Iso (use 'get' or 'toList')";
        traverseWithKey =
          _: _: _:
          unsupported "get'" "a Lens or Iso (use 'get' or 'toList')";
        filterWithKey =
          _: _: _:
          unsupported "get'" "a Lens or Iso (use 'get' or 'toList')";
        rekey = _: getter: getter;
        setOnly =
          _: _: _:
          unsupported "get'" "a Lens or Iso (not a write-only Setter)";
      };

      adapters.Build = {
        adapt = _: std.Function.id;
        left = std.Result.Ok;
        first = _: unsupported "build" "a Prism or Iso";
        traverse = _: _: unsupported "build" "a Prism or Iso";
        traverseWithKey = _: _: unsupported "build" "a Prism or Iso";
        filterWithKey = _: _: unsupported "build" "a Prism or Iso";
        rekey = _: built: built;
        setOnly = _: _: unsupported "build" "a Prism or Iso";
      };

      adapters.Exchange = {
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
        traverseWithKey = _: _: unsupported "invert" "an Iso";
        filterWithKey = _: _: unsupported "invert" "an Iso";
        rekey = _: exchange: exchange;
        setOnly = _: _: unsupported "invert" "an Iso";
      };
    in
    {
      composable- = std.Composable;
      traversable- = std.Traversable;

      run = std.Contract.abstract std.Function;

      pipe =
        inner:
        std.object {
          optic- = std.Optic.prototype-;
          run = next: adapter: self.run (inner.run next) adapter;
        };

      id = std.atom std.Optic.id;

      # Total / Iso / Prism operations
      get' = whole: whole |> self.run (_: std.Function.id) adapters.Get;
      to = self.get';

      build = part: self.run (_: part) adapters.Build;
      from = self.build;

      invert = std.atom (
        self.run == std.Contract.Abstract
        |> std.Bool.branch std.Contract.Abstract (
          let
            exchanged = self.run (_: {
              to = std.Function.id;
              from = std.Function.id;
            }) adapters.Exchange;
          in
          std.object {
            optic- = std.Optic.prototype-;
            run = inner: adapter: adapter.adapt exchanged.from exchanged.to (inner adapter);
          }
          |> std.seq exchanged
        )
      );

      # Unindexed update / read / traverse operations
      map = transform: whole: self.run (_: _: transform) adapters.Modify std.Option.None whole;
      set = value: self.map (std.Function.const value);

      foldMap =
        reducible: transform: whole:
        self.run (_: _: transform) (adapters.Forget reducible) std.Option.None whole;

      toList = self.foldMap std.List std.List.pure;
      get = self.foldMap std.Option.First std.Option.Some;
      fold =
        init: reducer: whole:
        whole |> self.toList |> std.List.fold init reducer;

      traverse =
        applicable: transform: whole:
        self.run (_: _: transform) (adapters.Star applicable) std.Option.None whole;

      # Keyed update / read / traverse operations
      mapWithKey =
        transform: whole:
        self.run (_: key: withKey "mapWithKey" key transform) adapters.Modify std.Option.None whole;
      setWithKey = transform: self.mapWithKey (key: _: transform key);

      foldMapWithKey =
        reducible: transform: whole:
        self.run (
          _: key: withKey "foldMapWithKey" key transform
        ) (adapters.Forget reducible) std.Option.None whole;

      toListWithKey = self.foldMapWithKey std.List (key: value: [ { inherit key value; } ]);
      getWithKey = self.foldMapWithKey std.Option.First (
        key: value: std.Option.Some { inherit key value; }
      );
      foldWithKey =
        init: reducer: whole:
        whole |> self.toListWithKey |> std.List.fold init (acc: { key, value }: reducer acc key value);

      traverseWithKey =
        applicable: transform: whole:
        self.run (
          _: key: withKey "traverseWithKey" key transform
        ) (adapters.Star applicable) std.Option.None whole;
    }
  );

  # Core optic constructors (each carries its own `std.test`)
  Iso =
    std.document "Constructs an `Iso` (`to: from: Optic`)."
    <| std.test (
      std.define (self: {
        test- = std.Test;
        targets = std.Contract.abstract std.List;

        cases.std.Optic.Iso = {
          implements = self.target |> std.test.implements std.Optic;
          fromTo =
            self.values
            |> std.test.forAll "std.Optic.Iso.fromTo" (
              source: (source |> self.target.to |> self.target.from) == source
            );
          toFrom =
            self.targets
            |> std.test.forAll "std.Optic.Iso.toFrom" (
              value: (value |> self.target.from |> self.target.to) == value
            );
        };
      })
    )
    <| std.callable (
      to: from:
      std.object {
        optic- = self.prototype-;
        run = inner: adapter: adapter.adapt to from (inner adapter);
      }
    );

  Lens =
    std.document "Constructs a `Lens` (`get': set: Optic`)."
    <| std.test (
      std.define (self: {
        test- = std.Test;
        parts = std.Contract.abstract std.List;

        cases.std.Optic.Lens = {
          implements = self.target |> std.test.implements std.Optic;
          getSet =
            self.values
            |> std.test.forAll "std.Optic.Lens.getSet" (
              whole:
              self.parts |> std.List.all (part: (whole |> self.target.set part |> self.target.get') == part)
            );
          setGet =
            self.values
            |> std.test.forAll "std.Optic.Lens.setGet" (
              whole: (whole |> self.target.set (whole |> self.target.get')) == whole
            );
          setSet =
            self.values
            |> std.test.forAll "std.Optic.Lens.setSet" (
              whole:
              self.parts
              |> std.List.product self.parts
              |> std.List.all (
                { _0, _1 }:
                (whole |> self.target.set _0 |> self.target.set _1) == (whole |> self.target.set _1)
              )
            );
        };
      })
    )
    <| std.callable (
      get: set:
      std.object {
        optic- = self.prototype-;
        run =
          inner: adapter:
          adapter.adapt (whole: {
            _0 = whole |> get;
            _1 = whole;
          }) (pair: pair._1 |> set pair._0) (adapter.first (inner adapter));
      }
    );

  Prism =
    std.document "Constructs a `Prism` (`get: build: Optic`)."
    <| std.test (
      std.define (self: {
        test- = std.Test;
        parts = std.Contract.abstract std.List;

        cases.std.Optic.Prism = {
          implements = self.target |> std.test.implements std.Optic;
          getBuild =
            self.parts
            |> std.test.forAll "std.Optic.Prism.getBuild" (
              part: (part |> self.target.build |> self.target.get) == std.Option.Some part
            );
          buildGet =
            self.values
            |> std.test.forAll "std.Optic.Prism.buildGet" (
              whole: whole |> self.target.get |> std.Option.all (part: (part |> self.target.build) == whole)
            );
        };
      })
    )
    <| std.callable (
      get: build:
      std.object {
        optic- = self.prototype-;
        run =
          inner: adapter:
          adapter.adapt
            (
              whole:
              whole
              |> get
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
    std.document "Constructs an `Affine` (`get: set: Optic`)."
    <| std.test (
      std.define (self: {
        test- = std.Test;
        parts = std.Contract.abstract std.List;

        cases.std.Optic.Affine = {
          implements = self.target |> std.test.implements std.Optic;
          getSet =
            self.values
            |> std.test.forAll "std.Optic.Affine.getSet" (
              whole:
              self.parts
              |> std.List.all (
                part:
                whole
                |> self.target.get
                |> std.Option.match {
                  Some = _: (whole |> self.target.set part |> self.target.get) == std.Option.Some part;
                  None = _: (whole |> self.target.set part) == whole;
                }
              )
            );
          setGet =
            self.values
            |> std.test.forAll "std.Optic.Affine.setGet" (
              whole: whole |> self.target.get |> std.Option.all (part: (whole |> self.target.set part) == whole)
            );
          setSet =
            self.values
            |> std.test.forAll "std.Optic.Affine.setSet" (
              whole:
              self.parts
              |> std.List.product self.parts
              |> std.List.all (
                { _0, _1 }:
                (whole |> self.target.set _0 |> self.target.set _1) == (whole |> self.target.set _1)
              )
            );
        };
      })
    )
    <| std.callable (
      get: set:
      std.object {
        optic- = self.prototype-;
        run =
          inner: adapter:
          adapter.adapt
            (
              whole:
              whole
              |> get
              |> std.Option.match {
                Some =
                  part:
                  std.Result.Ok {
                    _0 = part;
                    _1 = whole;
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
                adapter.adapt std.Function.id (pair: pair._1 |> set pair._0) (adapter.first (inner adapter))
              )
            );
      }
    );

  Traversal =
    std.document "Constructs a `Traversal` from a `std.Traversable` (`traversable: Optic`)."
    <| std.alias [ "each" ]
    <| std.test (
      std.define (self: {
        traversable- = std.test.of' std.Traversable;

        cases.std.Optic.Traversal = {
          implements = self.target |> std.test.implements std.Optic;
        };
      })
    )
    <| std.callable (
      traversable:
      std.object {
        optic- = self.prototype-;
        run = inner: adapter: adapter.traverse traversable (inner adapter);
      }
    );

  KeyedTraversal =
    std.document "Constructs a keyed `Traversal` from a `std.KeyedTraversable` (or a raw `traverseWithKey` via `KeyedTraversal.fromFn`)."
    <| std.alias [ "eachKeyed" ]
    <|
      std.callable (
        keyedTraversable:
        std.object {
          optic- = self.prototype-;
          run = inner: adapter: adapter.traverseWithKey keyedTraversable.traverseWithKey (inner adapter);
        }
      )
      // {
        fromFn =
          std.document "Constructs a keyed `Traversal` from a raw `traverseWithKey` function."
          <| std.alias [ "keyedTraversal" ]
          <| (
            traverseWithKeyFn:
            std.object {
              optic- = self.prototype-;
              run = inner: adapter: adapter.traverseWithKey traverseWithKeyFn (inner adapter);
            }
          );
      };

  Setter =
    std.document "Constructs a write-only `Setter` (`mapper: Optic`)."
    <| std.test (
      std.define (self: {
        producer- = std.test.of' std.Producer;

        cases.std.Optic.Setter = {
          implements = self.target |> std.test.implements std.Optic;
        };
      })
    )
    <| std.callable (
      mapper:
      std.object {
        optic- = self.prototype-;
        run = inner: adapter: adapter.setOnly mapper (inner adapter);
      }
    );

  # Common optics
  id =
    std.document "Identity `Iso` (`to = id`, `from = id`)."
    <| {
      optic- = self.prototype-;
      run = std.Function.id;
    };

  field =
    std.document "Safe `Affine` focusing on attrset field `key` when present."
    <| std.alias [ "tryField" ]
    <| (
      key:
      self.Affine (std.Attrs.get key) (
        value: record:
        record |> std.Attrs.containsKey key |> std.Bool.branch (record |> std.Attrs.set key value) record
      )
    );

  field' =
    std.document "Total `Lens` focusing on required attrset field `key` (throws on missing key)."
    <| (key: self.Lens (record: record.${key}) (value: record: record // { ${key} = value; }));

  path =
    std.document "Safe `Affine` focusing on nested attrset path `keys` when present."
    <| (keys: keys |> std.List.map self.field |> self.chain);

  path' =
    std.document "Total `Lens` focusing on required nested attrset path `keys` (throws on missing key)."
    <| (keys: keys |> std.List.map self.field' |> self.chain);

  fieldOr =
    key: default:
    self.Lens (record: record |> std.Attrs.get key |> std.Option.unwrapOr default) (std.Attrs.set key);

  optionalField =
    key:
    self.Lens (std.Attrs.get key) (
      option: record:
      option
      |> std.Option.match {
        Some = value: record |> std.Attrs.set key value;
        None = std.Function.const (record |> std.Attrs.remove key);
      }
    );

  index =
    position:
    self.Affine (std.List.get position) (value: std.List.update position (std.Function.const value));

  filtered =
    pred:
    self.Affine (std.Option.takeIfBy pred) (value: whole: pred whole |> std.Bool.branch value whole);

  data =
    std.document "Constructs a `Prism` focusing on a `std.Contract.Data` constructor."
    <| std.alias [ "ofData" ]
    <| (constructor: self.Prism (std.Contract.unwrap constructor) constructor);

  filteredWithKey =
    pred:
    std.object {
      optic- = self.prototype-;
      run = inner: adapter: adapter.filterWithKey pred (inner adapter);
    };

  rekeyed =
    mapper:
    std.object {
      optic- = self.prototype-;
      run = inner: adapter: adapter.rekey mapper (inner adapter);
    };
})
