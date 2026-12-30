{ std, ... }:
{
  std.Bijection =
    std.doc ''
      Lossless 1-to-1 bidirectional conversion (`to`, `from`), deriving `invert`, `modify`, `pipe`, `chain`, `asProjection`, `asInjection`, and `id`.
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
            B = self.target;
          in
          {
            spec- = std.test.Spec;
            targets = std.Value.abstract std.List;

            cases.std.Bijection = {
              conforms = B |> std.test.implements std.Bijection;
              fromTo = self.values |> std.test.forAll "std.Bijection.fromTo" (s: (s |> B.to |> B.from) == s);
              toFrom = self.targets |> std.test.forAll "std.Bijection.toFrom" (a: (a |> B.from |> B.to) == a);
            };
          }
        )
      )
      <| std.test.suite {
        addOne = {
          bijection- = std.test.specOf self;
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
        };
        composed = {
          bijection- = std.test.specOf self;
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
        invertAndModify =
          ((5 |> addOne.invert.to) == 4 && (5 |> addOne.modify (x: x * 2)) == 11 && (5 |> self.id.to) == 5)
          |> std.test.ok;
        asProjectionAndInjection =
          let
            proj = addOne.asProjection;
            inj = addOne.asInjection;
          in
          (
            (5 |> proj.get) == 6
            && (5 |> proj.set 10) == 9
            && (5 |> inj.tryGet) == std.Option.Some 6
            && (6 |> inj.build) == 5
          )
          |> std.test.ok;
      }
      <| {
        to = std.Value.abstract std.Callable;
        from = std.Value.abstract std.Callable;

        modify =
          f: s:
          s
          |> self.to
          |> f
          |> self.from;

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
            to = s: s |> self.to |> next.to;
            from = b: b |> next.from |> self.from;
          };

        chain = xs: xs |> std.List.fold std.Bijection.id (acc: next: acc.pipe next);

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
            set = a: _: a |> self.from;
          }
        );

        asInjection = std.atom (
          std.Injection
          |> std.fork {
            tryGet = s: std.Option.Some (s |> self.to);
            build = self.from;
          }
        );
      }
    );

  std.Projection =
    std.doc ''
      Composable field/part projection onto a Record/Product (`get`, `set`), deriving `modify`, `pipe`, `chain`, `field`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        tlsPort = self.chain [
          (self.field "server")
          (self.field "tls")
          (self.field "port")
        ];
        sampleCfg = {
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
            P = self.target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Projection = {
              conforms = P |> std.test.implements std.Projection;
              getSet =
                self.values
                |> std.test.forAll "std.Projection.getSet" (
                  s: self.parts |> std.List.all (a: (s |> P.set a |> P.get) == a)
                );
              setGet = self.values |> std.test.forAll "std.Projection.setGet" (s: (s |> P.set (s |> P.get)) == s);
              setSet =
                self.values
                |> std.test.forAll "std.Projection.setSet" (
                  s:
                  self.parts
                  |> std.List.product self.parts
                  |> std.List.all ({ fst, snd }: (s |> P.set fst |> P.set snd) == (s |> P.set snd))
                );
            };
          }
        )
      )
      <| std.test.suite {
        nestedField = {
          projection- = std.test.specOf self;
          target = tlsPort;
          values = [ sampleCfg ];
          parts = [
            80
            443
            8443
          ];
        };
        modifyPreservesSiblings =
          (sampleCfg |> tlsPort.modify (p: p + 1))
          |> std.test.eq {
            server = {
              host = "localhost";
              tls = {
                port = 444;
                strict = true;
              };
            };
          };
      }
      <| {
        get = std.Value.abstract std.Callable;
        set = std.Value.abstract std.Callable;

        modify = f: s: s |> self.set (f (s |> self.get));

        pipe =
          inner:
          std.Projection
          |> std.fork {
            get = s: s |> self.get |> inner.get;
            set = b: s: s |> self.modify (inner.set b);
          };

        chain = xs: xs |> std.List.fold std.Projection.id (acc: next: acc.pipe next);

        id = std.atom (
          std.Projection
          |> std.fork {
            get = std.Function.id;
            set = a: _: a;
          }
        );

        field =
          key:
          std.Projection
          |> std.fork {
            get = s: s.${key};
            set = v: s: s // { ${key} = v; };
          };
      }
    );

  std.Injection =
    std.doc ''
      Composable branch injection into a `Variant`/Sum (`tryGet`, `build`), deriving `modify`, `pipe`, `chain`, `ofData`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        someInj = self.ofData std.Option.Some;
        nestedSome = someInj.pipe someInj;
      in
      std.test.spec (
        std.object (
          { self, std, ... }:
          let
            I = self.target;
          in
          {
            spec- = std.test.Spec;
            parts = std.Value.abstract std.List;

            cases.std.Injection = {
              conforms = I |> std.test.implements std.Injection;
              tryGetBuild =
                self.parts
                |> std.test.forAll "std.Injection.tryGetBuild" (a: (a |> I.build |> I.tryGet) == std.Option.Some a);
              buildTryGet =
                self.values
                |> std.test.forAll "std.Injection.buildTryGet" (
                  s: s |> I.tryGet |> std.Option.all (a: (a |> I.build) == s)
                );
            };
          }
        )
      )
      <| std.test.suite {
        optionSome = {
          injection- = std.test.specOf self;
          target = someInj;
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
        };
        nestedOption = {
          injection- = std.test.specOf self;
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
        modifyOnlyMatchingBranch =
          (
            (std.Option.Some 3 |> someInj.modify (x: x * 2)) == std.Option.Some 6
            && (std.Option.None |> someInj.modify (x: x * 2)) == std.Option.None
          )
          |> std.test.ok;
      }
      <| {
        tryGet = std.Value.abstract std.Callable;
        build = std.Value.abstract std.Callable;

        modify = f: s: s |> self.tryGet |> std.Option.mapOr s (a: f a |> self.build);

        pipe =
          inner:
          std.Injection
          |> std.fork {
            tryGet = s: s |> self.tryGet |> std.Option.flatMap inner.tryGet;
            build = b: b |> inner.build |> self.build;
          };

        chain = xs: xs |> std.List.fold std.Injection.id (acc: next: acc.pipe next);

        id = std.atom (
          std.Injection
          |> std.fork {
            tryGet = std.Option.Some;
            build = std.Function.id;
          }
        );

        ofData =
          Ctor:
          std.Injection
          |> std.fork {
            tryGet = std.Value.unwrap Ctor;
            build = Ctor;
          };
      }
    );
}
