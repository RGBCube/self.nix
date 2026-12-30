{ std, ... }:
{
  std.Projection =
    std.doc ''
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
          traversable- = std.test.specOf std.Traversable;
          target = tlsPort;
          values = [ sampleCfg ];
          parts = [
            80
            443
            8443
          ];
          f = std.Int.add 1;
          g = std.Int.mul 2;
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
        traverseField =
          (sampleCfg |> tlsPort.traverse std.Option (p: (p > 0) |> std.Bool.thenSome (p + 1)))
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
            fA = self.field "a";
          in
          {
            composable- = std.test.specOf std.Composable;
            target = self;
            values = [
              self.id
              fA
            ];
            same =
              p: q:
              (deep |> p.get) == (deep |> q.get) && (deep |> p.set 99) == (deep |> q.set 99);
          };
      }
      <| {
        composable- = std.Composable;
        traversable- = std.Traversable;

        get = std.Value.abstract std.Function;
        set = std.Value.abstract std.Function;

        modify = f: s: s |> self.set (f (s |> self.get));
        map = self.modify;
        fold = init: f: s: f init (s |> self.get);
        traverse = A: f: s: f (s |> self.get) |> A.map (a: s |> self.set a);

        pipe =
          inner:
          std.Projection
          |> std.fork {
            get = s: s |> self.get |> inner.get;
            set = b: s: s |> self.modify (inner.set b);
          };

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
      Composable branch injection into a `Variant`/Sum (`composable-`, `traversable-`: `tryGet`, `build`), deriving `modify`, `map`, `fold`, `traverse`, `pipe`, `compose`, `chain`, `ofData`, and `id`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        someInj = self.ofData std.Option.Some;
        nestedSome = someInj.pipe someInj;
        errInj = self.ofData std.Result.Err;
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
          traversable- = std.test.specOf std.Traversable;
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
          f = std.Int.add 1;
          g = std.Int.mul 2;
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
        resultErrFocus =
          (
            (std.Result.Err "bad" |> errInj.map std.String.toUpper) == std.Result.Err "BAD"
            && (std.Result.Ok 5 |> errInj.map std.String.toUpper) == std.Result.Ok 5
            && (std.Result.Err "bad" |> errInj.toList) == [ "bad" ]
            && (std.Result.Ok 5 |> errInj.toList) == [ ]
            && (std.Result.Err "bad" |> errInj.traverse std.Option (e: std.Option.Some "${e}!"))
            == std.Option.Some (std.Result.Err "bad!")
            && (std.Result.Ok 5 |> errInj.traverse std.Option (e: std.Option.Some "${e}!"))
            == std.Option.Some (std.Result.Ok 5)
          )
          |> std.test.ok;
        modifyOnlyMatchingBranch =
          (
            (std.Option.Some 3 |> someInj.modify (x: x * 2)) == std.Option.Some 6
            && (std.Option.None |> someInj.modify (x: x * 2)) == std.Option.None
          )
          |> std.test.ok;
        composableLaws = {
          composable- = std.test.specOf std.Composable;
          target = self;
          values = [
            self.id
            someInj
            nestedSome
          ];
          same =
            p: q:
            let
              samples = [
                std.Option.None
                (std.Option.Some std.Option.None)
                (std.Option.Some (std.Option.Some (std.Option.Some 7)))
              ];
            in
            (samples |> std.List.all (s: (s |> p.tryGet) == (s |> q.tryGet)))
            && ((7 |> p.build) == (7 |> q.build));
        };
      }
      <| {
        composable- = std.Composable;
        traversable- = std.Traversable;

        tryGet = std.Value.abstract std.Function;
        build = std.Value.abstract std.Function;

        modify = f: s: s |> self.tryGet |> std.Option.mapOr s (a: f a |> self.build);
        map = self.modify;
        fold = init: f: s: s |> self.tryGet |> std.Option.mapOr init (f init);
        traverse =
          A: f: s:
          s |> self.tryGet |> std.Option.mapOr (A.pure s) (a: f a |> A.map self.build);

        pipe =
          inner:
          std.Injection
          |> std.fork {
            tryGet = s: s |> self.tryGet |> std.Option.flatMap inner.tryGet;
            build = b: b |> inner.build |> self.build;
          };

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

  std.Bijection =
    std.doc ''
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
          traversable- = std.test.specOf std.Traversable;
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
          f = std.Int.add 1;
          g = std.Int.mul 2;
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
        composableLaws = {
          composable- = std.test.specOf std.Composable;
          target = self;
          values = [
            self.id
            addOne
            negate
            composed
          ];
          same =
            a: b:
            [
              (-2)
              0
              5
            ]
            |> std.List.all (x: (x |> a.to) == (x |> b.to) && (x |> a.from) == (x |> b.from));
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
        composable- = std.Composable;
        traversable- = std.Traversable;

        to = std.Value.abstract std.Function;
        from = std.Value.abstract std.Function;

        modify =
          f: s:
          s
          |> self.to
          |> f
          |> self.from;
        map = self.modify;
        fold = init: f: s: f init (s |> self.to);
        traverse = A: f: s: f (s |> self.to) |> A.map self.from;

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
}
