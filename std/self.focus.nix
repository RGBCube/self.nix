{ std, ... }:
{
  Projection =
    std.document ''
      Composable field/part projection onto a Record/Product (`composable-`, `traversable-`: `get`, `set`), deriving `modify`, `map`, `fold`, `traverse`, `pipe`, `compose`, `chain`, `field`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        tlsPort = self.chain [
          (self.field "server")
          (self.field "tls")
          (self.field "port")
        ];
        sampleConfig = {
          server = {
            host = "localhost";
            tls = {
              port = 443;
              strict = true;
            };
          };
        };
      in
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Projection = {
              conforms = target |> std.test.implements std.Projection;
              getSet =
                self.values
                |> std.test.forAll "std.Projection.getSet" (
                  whole: self.parts |> std.List.all (part: (whole |> target.set part |> target.get) == part)
                );
              setGet =
                self.values
                |> std.test.forAll "std.Projection.setGet" (
                  whole: (whole |> target.set (whole |> target.get)) == whole
                );
              setSet =
                self.values
                |> std.test.forAll "std.Projection.setSet" (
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
      <| std.test.suite {
        nestedField = {
          projection- = (std.metadataOf self).std.test.spec;
          traversable- = (std.metadataOf std.Traversable).std.test.spec;
          target = tlsPort;
          values = [ sampleConfig ];
          parts = [
            80
            443
            8443
          ];
          f = std.Integer.add 1;
          g = std.Integer.mul 2;
        };
        modifyPreservesSiblings =
          (sampleConfig |> tlsPort.modify (port: port + 1))
          |> std.test.eq {
            server = {
              host = "localhost";
              tls = {
                port = 444;
                strict = true;
              };
            };
          };
        traverseField =
          (sampleConfig |> tlsPort.traverse std.Option (port: (port > 0) |> std.Boolean.thenSome (port + 1)))
          |> std.test.eq (
            std.Option.Some {
              server = {
                host = "localhost";
                tls = {
                  port = 444;
                  strict = true;
                };
              };
            }
          );
        composableLaws =
          let
            deep = {
              a = {
                a = {
                  a = 1;
                };
              };
            };
            fieldA = self.field "a";
          in
          {
            composable- = (std.metadataOf std.Composable).std.test.spec;
            target = self;
            values = [
              self.id
              fieldA
            ];
            same =
              left: right:
              (deep |> left.get) == (deep |> right.get) && (deep |> left.set 99) == (deep |> right.set 99);
          };
      }
      <| {
        composable- = std.Composable;
        traversable- = std.Traversable;

        get = std.Value.abstract std.Function;
        set = std.Value.abstract std.Function;

        modify = f: whole: whole |> self.set (f (whole |> self.get));
        map = self.modify;
        fold =
          init: f: whole:
          f init (whole |> self.get);
        traverse =
          applicable: f: whole:
          f (whole |> self.get) |> applicable.map (part: whole |> self.set part);

        pipe =
          inner:
          std.Projection
          |> std.fork {
            get = whole: whole |> self.get |> inner.get;
            set = part: whole: whole |> self.modify (inner.set part);
          };

        id = std.atom (
          std.Projection
          |> std.fork {
            get = std.Function.id;
            set = part: _: part;
          }
        );

        field =
          key:
          std.Projection
          |> std.fork {
            get = record: record.${key};
            set = value: record: record // { ${key} = value; };
          };
      }
    );

  Injection =
    std.document ''
      Composable branch injection into a `Variant`/Sum (`composable-`, `traversable-`: `tryGet`, `build`), deriving `modify`, `map`, `fold`, `traverse`, `pipe`, `compose`, `chain`, `ofData`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        someInjection = self.ofData std.Option.Some;
        nestedSome = someInjection.pipe someInjection;
        errInjection = self.ofData std.Result.Err;
      in
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Injection = {
              conforms = target |> std.test.implements std.Injection;
              tryGetBuild =
                self.parts
                |> std.test.forAll "std.Injection.tryGetBuild" (
                  part: (part |> target.build |> target.tryGet) == std.Option.Some part
                );
              buildTryGet =
                self.values
                |> std.test.forAll "std.Injection.buildTryGet" (
                  whole: whole |> target.tryGet |> std.Option.all (part: (part |> target.build) == whole)
                );
            };
          }
        )
      )
      <| std.test.suite {
        optionSome = {
          injection- = (std.metadataOf self).std.test.spec;
          traversable- = (std.metadataOf std.Traversable).std.test.spec;
          target = someInjection;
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
          f = std.Integer.add 1;
          g = std.Integer.mul 2;
        };
        nestedOption = {
          injection- = (std.metadataOf self).std.test.spec;
          target = nestedSome;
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
        resultErrFocus =
          (
            (std.Result.Err "bad" |> errInjection.map std.String.toUpper) == std.Result.Err "BAD"
            && (std.Result.Ok 5 |> errInjection.map std.String.toUpper) == std.Result.Ok 5
            && (std.Result.Err "bad" |> errInjection.toList) == [ "bad" ]
            && (std.Result.Ok 5 |> errInjection.toList) == [ ]
            &&
              (std.Result.Err "bad" |> errInjection.traverse std.Option (err: std.Option.Some "${err}!"))
              == std.Option.Some (std.Result.Err "bad!")
            &&
              (std.Result.Ok 5 |> errInjection.traverse std.Option (err: std.Option.Some "${err}!"))
              == std.Option.Some (std.Result.Ok 5)
          )
          |> std.test.ok;
        modifyOnlyMatchingBranch =
          (
            (std.Option.Some 3 |> someInjection.modify (x: x * 2)) == std.Option.Some 6
            && (std.Option.None |> someInjection.modify (x: x * 2)) == std.Option.None
          )
          |> std.test.ok;
        composableLaws = {
          composable- = (std.metadataOf std.Composable).std.test.spec;
          target = self;
          values = [
            self.id
            someInjection
            nestedSome
          ];
          same =
            left: right:
            let
              samples = [
                std.Option.None
                (std.Option.Some std.Option.None)
                (std.Option.Some (std.Option.Some (std.Option.Some 7)))
              ];
            in
            (samples |> std.List.all (sample: (sample |> left.tryGet) == (sample |> right.tryGet)))
            && ((7 |> left.build) == (7 |> right.build));
        };
      }
      <| {
        composable- = std.Composable;
        traversable- = std.Traversable;

        tryGet = std.Value.abstract std.Function;
        build = std.Value.abstract std.Function;

        modify = f: whole: whole |> self.tryGet |> std.Option.mapOr whole (part: f part |> self.build);
        map = self.modify;
        fold =
          init: f: whole:
          whole |> self.tryGet |> std.Option.mapOr init (f init);
        traverse =
          applicable: f: whole:
          whole
          |> self.tryGet
          |> std.Option.mapOr (applicable.pure whole) (part: f part |> applicable.map self.build);

        pipe =
          inner:
          std.Injection
          |> std.fork {
            tryGet = whole: whole |> self.tryGet |> std.Option.flatMap inner.tryGet;
            build = part: part |> inner.build |> self.build;
          };

        id = std.atom (
          std.Injection
          |> std.fork {
            tryGet = std.Option.Some;
            build = std.Function.id;
          }
        );

        ofData =
          constructor:
          std.Injection
          |> std.fork {
            tryGet = std.Value.unwrap constructor;
            build = constructor;
          };
      }
    );

  Bijection =
    std.document ''
      Lossless 1-to-1 bidirectional conversion (`composable-`, `traversable-`: `to`, `from`), deriving `invert`, `modify`, `map`, `fold`, `traverse`, `pipe`, `compose`, `chain`, `asProjection`, `asInjection`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        addOne =
          self
          |> std.fork {
            to = x: x + 1;
            from = x: x - 1;
          };
        negate =
          self
          |> std.fork {
            to = x: -x;
            from = x: -x;
          };
        composed = addOne.pipe negate;
      in
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            inherit (self) target;
          in
          {
            spec- = std.test.Spec;
            targets = std.Value.abstract std.List;

            cases.std.Bijection = {
              conforms = target |> std.test.implements std.Bijection;
              fromTo =
                self.values
                |> std.test.forAll "std.Bijection.fromTo" (source: (source |> target.to |> target.from) == source);
              toFrom =
                self.targets
                |> std.test.forAll "std.Bijection.toFrom" (value: (value |> target.from |> target.to) == value);
            };
          }
        )
      )
      <| std.test.suite {
        addOne = {
          bijection- = (std.metadataOf self).std.test.spec;
          traversable- = (std.metadataOf std.Traversable).std.test.spec;
          target = addOne;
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
          f = std.Integer.add 1;
          g = std.Integer.mul 2;
        };
        composed = {
          bijection- = (std.metadataOf self).std.test.spec;
          target = composed;
          values = [
            (-2)
            0
            3
          ];
          targets = [
            1
            0
            (-4)
          ];
        };
        composableLaws = {
          composable- = (std.metadataOf std.Composable).std.test.spec;
          target = self;
          values = [
            self.id
            addOne
            negate
            composed
          ];
          same =
            left: right:
            [
              (-2)
              0
              5
            ]
            |> std.List.all (x: (x |> left.to) == (x |> right.to) && (x |> left.from) == (x |> right.from));
        };
        invertAndModify =
          ((5 |> addOne.invert.to) == 4 && (5 |> addOne.modify (x: x * 2)) == 11 && (5 |> self.id.to) == 5)
          |> std.test.ok;
        asProjectionAndInjection =
          let
            projection = addOne.asProjection;
            injection = addOne.asInjection;
          in
          (
            (5 |> projection.get) == 6
            && (5 |> projection.set 10) == 9
            && (5 |> injection.tryGet) == std.Option.Some 6
            && (6 |> injection.build) == 5
          )
          |> std.test.ok;
      }
      <| {
        composable- = std.Composable;
        traversable- = std.Traversable;

        to = std.Value.abstract std.Function;
        from = std.Value.abstract std.Function;

        modify =
          f: source:
          source
          |> self.to
          |> f
          |> self.from;
        map = self.modify;
        fold =
          init: f: source:
          f init (source |> self.to);
        traverse =
          applicable: f: source:
          f (source |> self.to) |> applicable.map self.from;

        invert = std.atom (
          std.Bijection
          |> std.fork {
            to = self.from;
            from = self.to;
          }
        );

        pipe =
          next:
          std.Bijection
          |> std.fork {
            to = source: source |> self.to |> next.to;
            from = value: value |> next.from |> self.from;
          };

        id = std.atom (
          std.Bijection
          |> std.fork {
            to = std.Function.id;
            from = std.Function.id;
          }
        );

        asProjection = std.atom (
          std.Projection
          |> std.fork {
            get = self.to;
            set = value: _: value |> self.from;
          }
        );

        asInjection = std.atom (
          std.Injection
          |> std.fork {
            tryGet = source: std.Option.Some (source |> self.to);
            build = self.from;
          }
        );
      }
    );
}
