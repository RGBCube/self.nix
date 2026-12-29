# WARNING: This file was not read by a single human. Probably has some nice showcases though.

# Assertion suite verifying the self-contained single-arg bootstrap `default.nix`,
# unified value/type subtyping lattice (`std.Type.{Unit,Data,Struct,Tuple,Variant,from,memberOf,contains,check,check',unwrap,unwrap',describe}`,
# PascalCase `std.{Type,Any,Int,Bool,String,List,Attrs,Option,Result,Dag}`),
# `std.trivial.{id,const,functor,undefined,throwIf,fix}`, `root // { inherit self; }` lobby scope, and `demo.nix`.
let
  lobby = import ./demo.nix;

  assertEq =
    label: actual: expected:
    if actual == expected then
      true
    else
      throw "FAIL [${label}]: expected ${builtins.toJSON expected}, got ${builtins.toJSON actual}";

  sorted = lobby.std.List.sort;

  dagTest = import ./. (
    { std, ... }:
    {
      example.base = std.object (
        { std, ... }:
        {
          x = 1;
          y = std.merge [
            (std.contract std.Int)
            (std.order.early 0)
          ];
          required = std.contract std.String;
          maybePort = std.Option.Some 8080;
        }
      );
      example.altBase = {
        x = 99;
      };
      example.child = std.object (
        { example, std, ... }:
        std.merge [
          { base- = std.order.early example.base; }
          { x = std.resend (prev: prev + 10); }
          (std.when true { x = std.order.late 42; })
          { y = 7; }
          # Atomic ADT replacement: overriding `Some 8080` with `None` must replace, NOT field-merge!
          { maybePort = std.Option.None; }
        ]
      );
      example.resentOption = std.object (
        { example, std, ... }:
        {
          base- = example.base;
          maybePort = std.resend (std.Option.map (port: port + 1));
        }
      );
      example.overriddenParent = std.object (
        { example, std, ... }:
        std.merge [
          { base- = std.order.early example.base; }
          { base- = example.altBase; }
        ]
      );
      # Systemd-style DAG ordering: nest `between` infinitely without magic numbers!
      example.betweenChain = std.merge [
        ("start" |> std.order.label "base")
        (std.resend (prev: "${prev}->a") |> std.order.after "base" |> std.order.label "a")
        (std.resend (prev: "${prev}->b") |> std.order.after "a" |> std.order.label "b")
        (std.resend (prev: "${prev}->mid") |> std.order.between "a" "b" |> std.order.label "mid")
        (std.resend (prev: "${prev}->mid2") |> std.order.between "a" "mid" |> std.order.label "mid2")
      ];
      # Cycle detection: `a` after `b` AND `b` after `a`!
      example.cycle = std.merge [
        ("a" |> std.order.label "a" |> std.order.after "b")
        ("b" |> std.order.label "b" |> std.order.after "a")
      ];
      # Virtual milestone bridge: `early` before `order.normal` + `late` after `order.normal`!
      example.earlyToLate = std.merge [
        (std.order.before std.order.normal [
          "a"
          "a"
        ])
        (std.resend std.List.unique |> std.order.after std.order.normal)
      ];
      example.badType = std.object (
        { example, ... }:
        {
          base- = example.base;
          y = "not-an-int";
        }
      );
      example.missingRequired = std.object (
        { example, ... }:
        {
          base- = example.base;
        }
      );
      example.ambiguousResend = std.object (
        { example, std, ... }:
        {
          a- = {
            x = std.resend (prev: prev + 1);
          };
          b- = {
            x = std.resend (prev: prev * 2);
          };
          base-- = example.base;
        }
      );
      example.orderedResend = std.object (
        { example, std, ... }:
        {
          a-- = {
            x = std.resend (prev: prev + 1);
          };
          b- = {
            x = std.resend (prev: prev * 2);
          };
          base--- = example.base;
        }
      );
      # Orthogonal `_self` descriptor carrying BOTH `_merge` AND `_resend` on one record!
      example.combinedDescriptor = {
        _self = true;
        _merge = [ (std.order.early 10) ];
        _resend = prev: prev * 3;
      };
      # Struct contract violation tests (plain attrs schemas — no `std.Type.Struct` needed!)
      example.badEndpointField = std.object (
        { std, ... }:
        {
          endpoint = std.merge [
            (std.contract {
              host = std.String;
              port = std.Option std.Int;
            })
            (std.boundary {
              host = "localhost";
              port = std.Option.Some "not-an-int";
            })
          ];
        }
      );
      example.badEndpointExtra = std.object (
        { std, ... }:
        {
          endpoint = std.merge [
            (std.contract {
              host = std.String;
            })
            (std.boundary {
              host = "localhost";
              extra = 1;
            })
          ];
        }
      );
      # Value-as-type subtyping contract: `{ host = "localhost"; port = std.Option.None; }`
      example.disabledPort = std.object (
        { std, ... }:
        {
          ok = std.merge [
            (std.contract {
              host = "localhost";
              port = std.Option.None;
            })
            (std.boundary {
              host = "localhost";
              port = std.Option.None;
            })
          ];
          bad = std.merge [
            (std.contract {
              host = "localhost";
              port = std.Option.None;
            })
            (std.boundary {
              host = "localhost";
              port = std.Option.Some 80;
            })
          ];
        }
      );
    }
  );

  checks = [
    # 0. Clean DNS-like root, unified PascalCase `std`, `std.trivial`, and reserved `self` protection
    (assertEq "default.nix only exposes the bootstrap function (no raw kernel leak)"
      (builtins.isFunction (import ./.))
      true
    )
    (assertEq "root namespace has zero litter (only std + reverse-DNS domains)"
      (sorted (lobby.std.reflect lobby).slots.all)
      [
        "be"
        "com"
        "computer"
        "example"
        "org"
        "std"
      ]
    )
    (assertEq "std.kernel holds only evaluator internals (no duplicate string/list/option)"
      (sorted (lobby.std.reflect lobby.std.kernel).slots.all)
      [
        "def"
        "isAtomic"
        "isEvaluated"
        "keysOf"
        "renderPath"
        "runtime"
        "slot"
        "tag"
      ]
    )
    (assertEq "std.boundary.implicit collects predicates registered across modules (kernel/attrs/type)"
      (sorted (lobby.std.reflect lobby.std.boundary.implicit).slots.all)
      [
        "derivation"
        "evaluated"
        "type"
      ]
    )
    (assertEq "std.String slots.all has only String ops (type protocol lives in slots.meta!)"
      (sorted (lobby.std.reflect lobby.std.String).slots.all)
      [
        "addContextFrom"
        "chars"
        "contains"
        "discardContext"
        "empty"
        "endsWith"
        "getContext"
        "hasContext"
        "isEmpty"
        "join"
        "length"
        "lines"
        "match"
        "repeat"
        "replace"
        "replaceMany"
        "slice"
        "split"
        "startsWith"
        "stripEnd"
        "stripEnd'"
        "stripStart"
        "stripStart'"
        "toLower"
        "toUpper"
        "trim"
        "trimAny"
        "trimBy"
        "trimEnd"
        "trimEndAny"
        "trimEndBy"
        "trimEndMatches"
        "trimMatches"
        "trimStart"
        "trimStartAny"
        "trimStartBy"
        "trimStartMatches"
        "words"
      ]
    )
    (assertEq "std.String slots.meta exposes dunder type protocol cleanly"
      (sorted (lobby.std.reflect lobby.std.String).slots.meta)
      [
        "__description__"
        "__is__"
        "__unwrap__"
      ]
    )
    (assertEq "root rejects a top-level slot named 'self' (cannot silently shadow receiver)"
      (builtins.tryEval (
        lobby
        |> lobby.std.fork {
          self = 1;
        }
      )).success
      false
    )
    (assertEq "std.List.once + std.List.empty work cleanly" (
      (42 |> lobby.std.List.once) ++ lobby.std.List.empty
    ) [ 42 ])
    (assertEq "std.trivial.{id,const,fix} work cleanly (fixedPoints dropped)" ((lobby.std.trivial.fix
      (self: {
        a = lobby.std.trivial.id 1;
        b = self.a + (lobby.std.trivial.const 2 "ignored");
      })
    ).b
    ) 3)
    (assertEq "std.trivial.functor makes an attrs callable while preserving fields" (
      let
        inc = lobby.std.trivial.functor (x: x + 1) // {
          tag = "inc";
        };
      in
      "${inc.tag}:${toString (inc 41)}"
    ) "inc:42")
    (assertEq "std.trivial.undefined throws when forced"
      (builtins.tryEval lobby.std.trivial.undefined).success
      false
    )

    # 1. Unified value/type subtyping lattice + PascalCase `std.{Option,Result,List,Attrs,String,Int,Bool}`
    (assertEq "Option.Some uses pure { __type__ = std.Option.Some; __value__ = v; } data (JSON-safe!)"
      (lobby.std.Option.Some 213)
      {
        __type__ = "std.Option.Some";
        __value__ = 213;
      }
    )
    (assertEq "Option.None is pure unit data { __type__ = std.Option.None; } (JSON-safe & == safe!)"
      lobby.std.Option.None
      {
        __type__ = "std.Option.None";
      }
    )
    (assertEq "toJSON on Option.None succeeds cleanly (no undefined thunk inside value!)"
      (builtins.toJSON lobby.std.Option.None)
      ''{"__type__":"std.Option.None"}''
    )
    (assertEq "subtyping: 3 |> std.Type.memberOf 3 and 3 |> std.Type.contains 3" (
      (3 |> lobby.std.Type.memberOf 3)
      && !(3 |> lobby.std.Type.memberOf 4)
      && (lobby.std.Int |> lobby.std.Type.contains 3)
      && !(lobby.std.Int |> lobby.std.Type.contains "no")
    ) true)
    (assertEq "std.Type.check / check' narrow values into Option / throw without unwrapping ADT payload"
      (
        let
          rgb = lobby.example.Color.Rgb {
            r = 1;
            g = 2;
            b = 3;
          };
        in
        (rgb |> lobby.std.Type.check lobby.example.Color.Rgb) == lobby.std.Option.Some rgb
        && (42 |> lobby.std.Type.check lobby.example.Color.Rgb) == lobby.std.Option.None
        && (rgb |> lobby.std.Type.check' lobby.example.Color.Rgb) == rgb
        && !(builtins.tryEval (42 |> lobby.std.Type.check' lobby.example.Color.Rgb)).success
      )
      true
    )
    (assertEq "std.Type.describe formats canonical std.* names and singletons cleanly" (
      (lobby.std.Type.describe lobby.std.Option == "std.Option.None | std.Option.Some<std.Any>")
      && (lobby.std.Type.describe (lobby.std.Option 3) == "std.Option.None | std.Option.Some<3>")
      && (lobby.std.Type.describe (lobby.std.List lobby.std.String) == "std.List<std.String>")
      && (lobby.std.Type.describe (lobby.std.Attrs lobby.std.Int) == "std.Attrs<std.Int>")
    ) true)
    (assertEq "std.Type matches all type objects (including std.Type itself) and rejects values" (
      (lobby.std.Int |> lobby.std.Type.memberOf lobby.std.Type)
      && (lobby.std.Type |> lobby.std.Type.memberOf lobby.std.Type)
      && (lobby.example.Color |> lobby.std.Type.memberOf lobby.std.Type)
      && (
        lobby.std.Option.Some lobby.std.Int |> lobby.std.Type.memberOf (lobby.std.Option lobby.std.Type)
      )
      && !(42 |> lobby.std.Type.memberOf lobby.std.Type)
    ) true)
    (assertEq "std.Type name pred builds custom named predicate types directly" (
      let
        Positive = lobby.std.Type "Positive" (n: (n |> lobby.std.Type.memberOf lobby.std.Int) && n > 0);
      in
      (lobby.std.Type.describe Positive == "Positive")
      && (5 |> lobby.std.Type.memberOf Positive)
      && !(0 |> lobby.std.Type.memberOf Positive)
      && (5 |> lobby.std.Type.unwrap' Positive) == 5
      && !(builtins.tryEval (0 |> lobby.std.Type.unwrap' Positive)).success
    ) true)
    (assertEq "Option.None works directly as a singleton type via std.Type.memberOf" (
      (lobby.std.Option.None |> lobby.std.Type.memberOf lobby.std.Option.None)
      && !(lobby.std.Option.Some 1 |> lobby.std.Type.memberOf lobby.std.Option.None)
    ) true)
    (assertEq "unwrapping Option.None via std.Type.unwrap' yields lazy undefined that throws if forced"
      (builtins.tryEval (lobby.std.Option.None |> lobby.std.Type.unwrap' lobby.std.Option.None)).success
      false
    )
    (assertEq "std.Type.memberOf + std.Type.unwrap / unwrap' work directly on Option.Some" (
      (lobby.std.Option.Some 7 |> lobby.std.Type.memberOf lobby.std.Option.Some)
      &&
        (lobby.std.Option.Some 7 |> lobby.std.Type.unwrap lobby.std.Option.Some) == lobby.std.Option.Some 7
      && (42 |> lobby.std.Type.unwrap lobby.std.Option.Some) == lobby.std.Option.None
      && (lobby.std.Option.Some 7 |> lobby.std.Type.unwrap' lobby.std.Option.Some) == 7
    ) true)
    (assertEq "std.Type.memberOf Option.Some stays lazy on payload (does not force inner throw)" (
      lobby.std.Option.Some (throw "boom") |> lobby.std.Type.memberOf lobby.std.Option.Some
    ) true)
    (assertEq "unapplied std.Option nests inside type.variant cleanly (zero Option.unwrap collision!)" (
      let
        V = lobby.std.Type.Variant {
          opt = lobby.std.Option;
          num = lobby.std.Int;
        };
        run = V.match {
          opt = lobby.std.Option.mapOr "empty" (x: "some:${toString x}");
          num = n: "num:${toString n}";
        };
      in
      (run lobby.std.Option.None == "empty")
      && (run (lobby.std.Option.Some 9) == "some:9")
      && (run 4 == "num:4")
    ) true)
    (assertEq "subtyping: std.Option 3 accepts None and Some 3, rejects Some 4" (
      let
        optThree = lobby.std.Option 3;
      in
      (lobby.std.Option.None |> lobby.std.Type.memberOf optThree)
      && (lobby.std.Option.Some 3 |> lobby.std.Type.memberOf optThree)
      && !(lobby.std.Option.Some 4 |> lobby.std.Type.memberOf optThree)
    ) true)
    (assertEq "subtyping: std.Option example.Color.Rgb validates nominal Rgb payload" (
      let
        optRgb = lobby.std.Option lobby.example.Color.Rgb;
      in
      (lobby.std.Option.None |> lobby.std.Type.memberOf optRgb)
      && (
        lobby.std.Option.Some (
          lobby.example.Color.Rgb {
            r = 1;
            g = 2;
            b = 3;
          }
        )
        |> lobby.std.Type.memberOf optRgb
      )
      && !(
        lobby.std.Option.Some (
          lobby.example.Color.Rgb {
            r = "bad";
            g = 2;
            b = 3;
          }
        )
        |> lobby.std.Type.memberOf optRgb
      )
    ) true)
    (assertEq "subtyping: std.Option (Rgb { r = 255; g = Int; b = 0; }) matches partial ADT pattern" (
      let
        optRed = lobby.std.Option (
          lobby.example.Color.Rgb {
            r = 255;
            g = lobby.std.Int;
            b = 0;
          }
        );
      in
      (
        lobby.std.Option.Some (
          lobby.example.Color.Rgb {
            r = 255;
            g = 128;
            b = 0;
          }
        )
        |> lobby.std.Type.memberOf optRed
      )
      && !(
        lobby.std.Option.Some (
          lobby.example.Color.Rgb {
            r = 0;
            g = 128;
            b = 0;
          }
        )
        |> lobby.std.Type.memberOf optRed
      )
    ) true)
    (assertEq "subtyping: std.List 3 accepts [ 3 3 ] and rejects [ 3 4 ]" (
      (
        [
          3
          3
        ]
        |> lobby.std.Type.memberOf (lobby.std.List 3)
      )
      && !(
        [
          3
          4
        ]
        |> lobby.std.Type.memberOf (lobby.std.List 3)
      )
    ) true)
    (assertEq "subtyping: std.Attrs and std.Attrs V both exclude nominal ADTs while accepting attrs" (
      (
        {
          a = 1;
          b = 2;
        }
        |> lobby.std.Type.memberOf lobby.std.Attrs
      )
      && (
        {
          a = 1;
          b = 2;
        }
        |> lobby.std.Type.memberOf (lobby.std.Attrs lobby.std.Int)
      )
      && !(
        {
          a = 1;
          b = "no";
        }
        |> lobby.std.Type.memberOf (lobby.std.Attrs lobby.std.Int)
      )
      && !(lobby.std.Option.None |> lobby.std.Type.memberOf lobby.std.Attrs)
      && !(lobby.std.Option.None |> lobby.std.Type.memberOf (lobby.std.Attrs lobby.std.String))
      && !(lobby.std.Option.Some 1 |> lobby.std.Type.memberOf lobby.std.Attrs)
      && !(lobby.std.Option.Some 1 |> lobby.std.Type.memberOf (lobby.std.Attrs lobby.std.Any))
    ) true)
    (assertEq "subtyping: tuple [ 1 std.String ] matches exact length and element schemas" (
      (
        [
          1
          "ok"
        ]
        |> lobby.std.Type.memberOf [
          1
          lobby.std.String
        ]
      )
      && !(
        [
          2
          "ok"
        ]
        |> lobby.std.Type.memberOf [
          1
          lobby.std.String
        ]
      )
      && !(
        [
          1
        ]
        |> lobby.std.Type.memberOf [
          1
          lobby.std.String
        ]
      )
    ) true)
    (assertEq "subtyping: type.variant works directly over string literals" (
      let
        Method = lobby.std.Type.Variant {
          get = "GET";
          post = "POST";
        };
      in
      ("GET" |> lobby.std.Type.memberOf Method)
      && !("DELETE" |> lobby.std.Type.memberOf Method)
      &&
        (
          "POST"
          |> Method.match {
            get = s: "r:${s}";
            post = s: "w:${s}";
          }
        ) == "w:POST"
    ) true)
    (assertEq "subtyping: contract accepts Option.None directly as a singleton schema" (
      dagTest.example.disabledPort.ok.port == lobby.std.Option.None
      && !(builtins.tryEval dagTest.example.disabledPort.bad).success
    ) true)
    (assertEq "nested variant via variant- matches inner http.Error without double-wrapping" (
      lobby.example.http.Error.Server "502"
      |> lobby.example.app.Error.match {
        http = lobby.example.http.Error.match {
          NotFound = lobby.std.trivial.const "404";
          Server = code: "http:${code}";
        };
        Io = msg: "io:${msg}";
        Cancelled = lobby.std.trivial.const "cancelled";
      }
    ) "http:502")
    (assertEq "nested variant unit value matches without forcing undefined" (
      lobby.example.app.Error.Cancelled
      |> lobby.example.app.Error.match {
        http = lobby.std.trivial.const "http";
        Io = lobby.std.trivial.const "io";
        Cancelled = lobby.std.trivial.const "cancelled";
      }
    ) "cancelled")
    (assertEq "nested variant unit handler throws undefined if it forces its payload"
      (builtins.tryEval (
        lobby.example.app.Error.Cancelled
        |> lobby.example.app.Error.match {
          http = lobby.std.trivial.const "http";
          Io = lobby.std.trivial.const "io";
          Cancelled = x: "${toString x}";
        }
      )).success
      false
    )
    (assertEq "type.variant works directly over primitive types too (String | Int | Bool)" (
      42
      |> lobby.example.Scalar.match {
        String = s: "s:${s}";
        Int = n: "n:${toString n}";
        Bool = b: if b then "true" else "false";
      }
    ) "n:42")
    (assertEq "plain attrs schema validates Self objects (ignores __mirror__) and plain attrs" (
      lobby.org.kotlinlang.ktfmt.release
      |> lobby.std.Type.memberOf {
        version = lobby.std.String;
        hash = lobby.std.String;
      }
    ) true)
    (assertEq "struct contract passes valid service endpoint" lobby.example.service.endpoint.host
      "localhost"
    )
    (assertEq "struct contract rejects bad nested Option field type"
      (builtins.tryEval dagTest.example.badEndpointField.endpoint).success
      false
    )
    (assertEq "struct contract rejects extra unexpected fields"
      (builtins.tryEval dagTest.example.badEndpointExtra.endpoint).success
      false
    )
    (assertEq "typed data Rgb validates nominal payload and matches destructured fields" (
      lobby.example.service.accent
      |> lobby.example.Color.match {
        Rgb =
          {
            r,
            g,
            b,
          }:
          "rgb(${toString r},${toString g},${toString b})";
        Transparent = lobby.std.trivial.const "transparent";
      }
    ) "rgb(255,128,0)")
    (assertEq "Rgb itself (not only Color) rejects invalid struct payload" (
      let
        badRgb = lobby.example.Color.Rgb {
          r = "bad";
          g = 0;
          b = 0;
        };
      in
      !(badRgb |> lobby.std.Type.memberOf lobby.example.Color.Rgb)
      && !(badRgb |> lobby.std.Type.memberOf lobby.example.Color)
    ) true)
    (assertEq "type.variant.match rejects non-exhaustive handlers"
      (builtins.tryEval (
        lobby.example.app.Error.Cancelled
        |> lobby.example.app.Error.match {
          http = lobby.std.trivial.id;
          Io = lobby.std.trivial.id;
        }
      )).success
      false
    )
    (assertEq "type.variant.match rejects mismatched type"
      (builtins.tryEval (
        lobby.std.Option.None
        |> lobby.example.app.Error.match {
          http = lobby.std.trivial.id;
          Io = lobby.std.trivial.id;
          Cancelled = lobby.std.trivial.const "cancelled";
        }
      )).success
      false
    )
    (assertEq
      "Type.Variant.matchOr dispatches handled arms, passes unhandled arms to fallback, and rejects typos/non-members"
      (
        let
          describeColor = lobby.example.Color.matchOr (c: "fallback:${c.__type__}") {
            Rgb =
              {
                r,
                g,
                b,
              }:
              "rgb(${toString r},${toString g},${toString b})";
          };
        in
        (describeColor lobby.example.service.accent) == "rgb(255,128,0)"
        && (describeColor lobby.example.Color.Transparent) == "fallback:example.Color.Transparent"
        && !(builtins.tryEval (describeColor 42)).success
        && !(builtins.tryEval (
          lobby.example.Color.Transparent
          |> lobby.example.Color.matchOr (lobby.std.trivial.const "x") {
            Typo = lobby.std.trivial.id;
          }
        )).success
      )
      true
    )
    (assertEq "pipe-last cmp.gt + Bool.thenSome" (
      5
      |> lobby.std.cmp.gt 2
      |> lobby.std.Bool.thenSome 42
      |> lobby.std.Option.unwrap'
    ) 42)
    (assertEq "Bool.thenSome false is lazy (does not force value)" (
      (false |> lobby.std.Bool.thenSome (throw "boom")) == lobby.std.Option.None
    ) true)
    (assertEq "Option pipe chain: map -> filter -> unwrapOr" (
      lobby.std.Option.Some 20
      |> lobby.std.Option.map (x: x * 2)
      |> lobby.std.Option.filter (lobby.std.cmp.gt 30)
      |> lobby.std.Option.unwrapOr 0
    ) 40)
    (assertEq "Option flatMap + okOr -> Result" (
      lobby.std.Option.Some 5
      |> lobby.std.Option.flatMap (x: lobby.std.Option.Some (x + 1))
      |> lobby.std.Option.okOr "missing"
      |> lobby.std.Result.unwrap'
    ) 6)
    (assertEq "Option None okOr -> Result Err + flatMapErr recovery" (
      lobby.std.Option.None
      |> lobby.std.Option.okOr "boom"
      |> lobby.std.Result.mapErr (e: "err:${e}")
      |> lobby.std.Result.flatMapErr (e: lobby.std.Result.Ok "recovered:${e}")
      |> lobby.std.Result.unwrap'
    ) "recovered:err:boom")
    (assertEq
      "Result Err duals (unwrapErrOr/unwrapOkOrErr/mapErrOr/flattenErr/toListErr/toOptionErr/swap) & checked flatten"
      (
        (lobby.std.Result.Err "bad" |> lobby.std.Result.unwrapErrOr "ok") == "bad"
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.unwrapErrOr "ok") == "ok"
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.unwrapOkOrErr) == 1
        && (lobby.std.Result.Err 2 |> lobby.std.Result.unwrapOkOrErr) == 2
        && (lobby.std.Result.Err "bad" |> lobby.std.Result.mapErrOr "ok" (e: "e:${e}")) == "e:bad"
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.mapErrOr "ok" (e: "e:${e}")) == "ok"
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.swap) == lobby.std.Result.Err 1
        && (lobby.std.Result.Err "e" |> lobby.std.Result.swap) == lobby.std.Result.Ok "e"
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.toOption) == lobby.std.Option.Some 1
        && (lobby.std.Result.Err "e" |> lobby.std.Result.toOptionErr) == lobby.std.Option.Some "e"
        && (lobby.std.Result.Err "e" |> lobby.std.Result.toListErr) == [ "e" ]
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.toListErr) == [ ]
        &&
          (lobby.std.Option.Some 2 |> lobby.std.Option.zipWith lobby.std.Int.add (lobby.std.Option.Some 3))
          == lobby.std.Option.Some 5
        &&
          (lobby.std.Option.Some (lobby.std.Option.Some 3) |> lobby.std.Option.flatten)
          == lobby.std.Option.Some 3
        && !(builtins.tryEval (lobby.std.Option.Some 3 |> lobby.std.Option.flatten)).success
        &&
          (lobby.std.Result.Ok (lobby.std.Result.Ok 3) |> lobby.std.Result.flatten) == lobby.std.Result.Ok 3
        && !(builtins.tryEval (lobby.std.Result.Ok 3 |> lobby.std.Result.flatten)).success
        &&
          (lobby.std.Result.Err (lobby.std.Result.Ok 3) |> lobby.std.Result.flattenErr)
          == lobby.std.Result.Ok 3
        &&
          (lobby.std.Result.Err (lobby.std.Result.Err "e") |> lobby.std.Result.flattenErr)
          == lobby.std.Result.Err "e"
        && !(builtins.tryEval (lobby.std.Result.Err 3 |> lobby.std.Result.flattenErr)).success
      )
      true
    )
    (assertEq "List.filterMap keeps Some values cleanly"
      (
        [
          1
          2
          3
          4
        ]
        |> lobby.std.List.filterMap (n: n |> lobby.std.cmp.gt 2 |> lobby.std.Bool.thenSome (n * 10))
      )
      [
        30
        40
      ]
    )
    (assertEq "List.findMap short-circuits lazily on first Some" (
      [
        1
        2
        (throw "must not be evaluated")
      ]
      |> lobby.std.List.findMap (n: n |> lobby.std.cmp.eq 2 |> lobby.std.Bool.thenSome "found-two")
      |> lobby.std.Option.unwrap'
    ) "found-two")
    (assertEq "Option.collect succeeds when all Some"
      (
        [
          (lobby.std.Option.Some 1)
          (lobby.std.Option.Some 2)
        ]
        |> lobby.std.Option.collect
        |> lobby.std.Option.unwrap'
      )
      [
        1
        2
      ]
    )
    (assertEq "Option.collect short-circuits on None" (
      (
        [
          (lobby.std.Option.Some 1)
          lobby.std.Option.None
          (throw "must not be evaluated")
        ]
        |> lobby.std.Option.collect
      ) == lobby.std.Option.None
    ) true)
    (assertEq "Result.collect short-circuits on first Err" (
      [
        (lobby.std.Result.Ok 1)
        (lobby.std.Result.Err "bad")
        (throw "must not be evaluated")
      ]
      |> lobby.std.Result.collect
      |> lobby.std.Result.unwrapErr'
    ) "bad")
    (assertEq
      "Option.{any,all} and Result.{any,all,anyErr,allErr} treat Option/Result as 0-or-1 containers"
      (
        (lobby.std.Option.Some 5 |> lobby.std.Option.any (lobby.std.cmp.gt 3))
        && !(lobby.std.Option.None |> lobby.std.Option.any (lobby.std.cmp.gt 3))
        && (lobby.std.Option.None |> lobby.std.Option.all (lobby.std.cmp.gt 3))
        && (lobby.std.Result.Ok 5 |> lobby.std.Result.any (lobby.std.cmp.gt 3))
        && (lobby.std.Result.Err "e" |> lobby.std.Result.all (lobby.std.cmp.gt 3))
        && (lobby.std.Result.Err "boom" |> lobby.std.Result.anyErr (lobby.std.cmp.eq "boom"))
        && (lobby.std.Result.Ok 1 |> lobby.std.Result.allErr (lobby.std.cmp.eq "boom"))
      )
      true
    )
    (assertEq "trivial.{flip,compose} work cleanly" (
      (10 |> lobby.std.trivial.flip lobby.std.Int.sub 3) == (-7)
      && (5 |> lobby.std.trivial.compose (lobby.std.Int.mul 2) (lobby.std.Int.add 1)) == 12
    ) true)
    (assertEq "Int math operations, safe/fallible div/mod/parse work cleanly" (
      (10 |> lobby.std.Int.sub 3) == 7
      && (10 |> lobby.std.Int.div 3) == lobby.std.Option.Some 3
      && (10 |> lobby.std.Int.div 0) == lobby.std.Option.None
      && (10 |> lobby.std.Int.div' 3) == 3
      && !(builtins.tryEval (10 |> lobby.std.Int.div' 0)).success
      && (10 |> lobby.std.Int.mod 3) == lobby.std.Option.Some 1
      && (10 |> lobby.std.Int.mod 0) == lobby.std.Option.None
      && (10 |> lobby.std.Int.mod' 3) == 1
      && !(builtins.tryEval (10 |> lobby.std.Int.mod' 0)).success
      && (-5 |> lobby.std.Int.abs) == 5
      && (50 |> lobby.std.Int.clamp 0 10) == 10
      && (4 |> lobby.std.Int.isEven)
      && (5 |> lobby.std.Int.isOdd)
      && (("-42" |> lobby.std.Int.parse) == lobby.std.Option.Some (-42))
      && (("-42" |> lobby.std.Int.parse') == (-42))
      && (("007" |> lobby.std.Int.parse) == lobby.std.Option.None)
      && (("abc" |> lobby.std.Int.parse) == lobby.std.Option.None)
      && !(builtins.tryEval ("abc" |> lobby.std.Int.parse')).success
    ) true)
    (assertEq "String.{toLower,contains,chars,split,lines,words,trim*,startsWith,endsWith,repeat}" (
      ("HeLLo" |> lobby.std.String.toLower) == "hello"
      && ("foo.bar.baz" |> lobby.std.String.contains ".bar.")
      && !("foo.bar" |> lobby.std.String.contains "qux")
      && ("hello-world" |> lobby.std.String.startsWith "hello-")
      && ("hello-world" |> lobby.std.String.endsWith "-world")
      &&
        ("ab" |> lobby.std.String.chars) == [
          "a"
          "b"
        ]
      &&
        ("a.b.c" |> lobby.std.String.split ".") == [
          "a"
          "b"
          "c"
        ]
      &&
        ("a\nb\n" |> lobby.std.String.lines) == [
          "a"
          "b"
        ]
      &&
        ("a\r\nb\nc\r\n" |> lobby.std.String.lines) == [
          "a"
          "b"
          "c"
        ]
      && ("a\r" |> lobby.std.String.lines) == [ "a\r" ]
      && ("\r\n" |> lobby.std.String.lines) == [ "" ]
      && ("" |> lobby.std.String.lines) == [ ]
      &&
        ("a\n\n" |> lobby.std.String.lines) == [
          "a"
          ""
        ]
      &&
        ("  one   two\tthree  " |> lobby.std.String.words) == [
          "one"
          "two"
          "three"
        ]
      && ("  hi \n\t " |> lobby.std.String.trim) == "hi"
      && ("  a\nb  " |> lobby.std.String.trim) == "a\nb"
      && ("  \n\t " |> lobby.std.String.trim) == ""
      && ("  hi  " |> lobby.std.String.trimStart) == "hi  "
      && ("  hi  " |> lobby.std.String.trimEnd) == "  hi"
      && ("///a/b///" |> lobby.std.String.trimMatches "/") == "a/b"
      && ("../../a" |> lobby.std.String.trimStartMatches "../") == "a"
      && ("bars.rs.rs" |> lobby.std.String.trimEndMatches ".rs") == "bars"
      && ("abc" |> lobby.std.String.trimMatches "") == "abc"
      &&
        (
          "./../a/b/"
          |> lobby.std.String.trimStartAny [
            "./"
            "../"
          ]
        ) == "a/b/"
      &&
        (
          "a/b/\\"
          |> lobby.std.String.trimEndAny [
            "/"
            "\\"
          ]
        ) == "a/b"
      &&
        (
          "/\\a/b\\/"
          |> lobby.std.String.trimAny [
            "/"
            "\\"
          ]
        ) == "a/b"
      && !(builtins.tryEval ("bars.rs" |> lobby.std.String.trimAny ".rs")).success
      && ("0004200" |> lobby.std.String.trimStartBy (lobby.std.cmp.eq "0")) == "4200"
      && ("0004200" |> lobby.std.String.trimEndBy (lobby.std.cmp.eq "0")) == "00042"
      && ("0004200" |> lobby.std.String.trimBy (lobby.std.cmp.eq "0")) == "42"
      && ("-" |> lobby.std.String.repeat 3) == "---"
    ) true)
    (assertEq
      "String.{match,hasContext,getContext,addContextFrom,discardContext} and Bool.{toString,thenString}"
      (
        let
          drv = derivation {
            name = "ctx-test";
            builder = "/bin/sh";
            system = "x86_64-linux";
          };
          withCtx = "a.b" |> lobby.std.String.addContextFrom "${drv}";
          ctx = withCtx |> lobby.std.String.getContext;
          copied = "plain" |> lobby.std.String.addContextFrom withCtx;
        in
        ("v1.23" |> lobby.std.String.match "v([0-9]+)\\.([0-9]+)") == lobby.std.Option.Some [
          "1"
          "23"
        ]
        && ("nope" |> lobby.std.String.match "[0-9]+") == lobby.std.Option.None
        && (withCtx |> lobby.std.String.hasContext)
        && !(ctx |> lobby.std.Attrs.isEmpty)
        && (copied |> lobby.std.String.hasContext)
        && (copied |> lobby.std.String.getContext) == ctx
        && !(copied |> lobby.std.String.discardContext |> lobby.std.String.hasContext)
        && (
          withCtx
          |> lobby.std.String.split "."
          |> lobby.std.List.head'
          |> lobby.std.String.hasContext
        )
        && (true |> lobby.std.Bool.toString) == "true"
        && (false |> lobby.std.Bool.toString) == "false"
        && (true |> lobby.std.Bool.thenString "yes") == "yes"
        && (false |> lobby.std.Bool.thenString "yes") == ""
      )
      true
    )
    (assertEq "Attrs.{setPath,fromPath}, std.Path, std.Float, std.Json, and std.Toml" (
      let
        sampleJson = {
          n = null;
          b = true;
          i = 42;
          f = 1.5;
          s = "ok";
          xs = [
            1
            "two"
            { nested = false; }
          ];
        };
        sampleToml = {
          b = true;
          i = 42;
          f = 1.5;
          s = "ok";
          xs = [
            1
            "two"
            { nested = false; }
          ];
        };
      in
      (
        {
          a.x = 1;
          b = 2;
        }
        |> lobby.std.Attrs.setPath [
          "a"
          "y"
        ] 3
      ) == {
        a = {
          x = 1;
          y = 3;
        };
        b = 2;
      }
      && (lobby.std.Attrs.fromPath [ "a" "b" ] 9) == { a.b = 9; }
      && (./README.md |> lobby.std.Type.memberOf lobby.std.Path)
      && !(("README.md") |> lobby.std.Type.memberOf lobby.std.Path)
      && (./README.md |> lobby.std.Path.exists)
      && (./. |> lobby.std.Path.append "README.md" |> lobby.std.Path.exists)
      && (./README.md |> lobby.std.Path.baseName) == "README.md"
      && ((./. |> lobby.std.Path.readDir).std == "directory")
      && (1.5 |> lobby.std.Type.memberOf lobby.std.Float)
      && !(1 |> lobby.std.Type.memberOf lobby.std.Float)
      && (sampleJson |> lobby.std.Type.memberOf lobby.std.Json)
      && (null |> lobby.std.Type.memberOf lobby.std.Json)
      && !((x: x) |> lobby.std.Type.memberOf lobby.std.Json)
      && !(./README.md |> lobby.std.Type.memberOf lobby.std.Json)
      && !(lobby.std.Option.None |> lobby.std.Type.memberOf lobby.std.Json)
      && (lobby.std.Type.describe lobby.std.Json == "std.Json")
      && (sampleJson |> lobby.std.Json.encode |> lobby.std.Json.decode') == sampleJson
      &&
        (lobby.org.kotlinlang.ktfmt.release |> lobby.std.Json.encode)
        == ''{"hash":"sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN","version":"0.55"}''
      && !(builtins.tryEval ((x: x) |> lobby.std.Json.encode)).success
      && (sampleToml |> lobby.std.Type.memberOf lobby.std.Toml)
      && !(sampleJson |> lobby.std.Type.memberOf lobby.std.Toml)
      && !(
        [
          1
          2
        ]
        |> lobby.std.Type.memberOf lobby.std.Toml
      )
      && (
        [
          1
          2
        ]
        |> lobby.std.Type.memberOf lobby.std.Toml.Value
      )
      && !(null |> lobby.std.Type.memberOf lobby.std.Toml.Value)
      && (lobby.std.Type.describe lobby.std.Toml == "std.Toml")
      && (lobby.std.Type.describe lobby.std.Toml.Value == "std.Toml.Value")
      &&
        ("a = 1\n[b]\nc = \"hi\"\n" |> lobby.std.Toml.decode') == {
          a = 1;
          b.c = "hi";
        }
    ) true)
    (assertEq
      "std.SemanticVersion parses, formats, rejects invalid SemVer 2.0.0, and sorts by §11 precedence"
      (
        let
          sv = lobby.std.SemanticVersion;
          v = "1.2.3-alpha.1+build.001" |> sv.parse';
          chain = [
            "1.0.0-alpha"
            "1.0.0-alpha.1"
            "1.0.0-alpha.beta"
            "1.0.0-beta"
            "1.0.0-beta.2"
            "1.0.0-beta.11"
            "1.0.0-rc.1"
            "1.0.0"
          ];
          shuffled = [
            "1.0.0"
            "1.0.0-beta.11"
            "1.0.0-alpha"
            "1.0.0-rc.1"
            "1.0.0-beta.2"
            "1.0.0-alpha.beta"
            "1.0.0-beta"
            "1.0.0-alpha.1"
          ];
        in
        (v |> lobby.std.Type.memberOf sv)
        && (v |> sv.toString) == "1.2.3-alpha.1+build.001"
        && (v |> sv.isPrerelease)
        && !("1.2.3" |> sv.parse' |> sv.isPrerelease)
        && ("1.0.0+a" |> sv.parse' |> sv.eq ("1.0.0+b" |> sv.parse'))
        && ("1.0.0" |> sv.parse' |> sv.ne ("1.0.1" |> sv.parse'))
        &&
          (lobby.std.List.repeat 3 "x") == [
            "x"
            "x"
            "x"
          ]
        && (lobby.std.List.repeat (-1) "x") == [ ]
        && ("1.0.0-alpha.2" |> sv.parse' |> sv.lt ("1.0.0-alpha.10" |> sv.parse'))
        && ("1.0.0-1" |> sv.parse' |> sv.lt ("1.0.0-alpha" |> sv.parse'))
        && ("1.0.0-01a" |> sv.parse |> lobby.std.Type.memberOf lobby.std.Option.Some)
        && ("01.2.3" |> sv.parse) == lobby.std.Option.None
        && ("1.2" |> sv.parse) == lobby.std.Option.None
        && ("1.2.3-01" |> sv.parse) == lobby.std.Option.None
        && ("1.2.3-alpha..1" |> sv.parse) == lobby.std.Option.None
        && ("1.2.3-" |> sv.parse) == lobby.std.Option.None
        && ("1.2.3+" |> sv.parse) == lobby.std.Option.None
        && !(builtins.tryEval ("bad" |> sv.parse')).success
        &&
          (
            shuffled
            |> lobby.std.List.map sv.parse'
            |> sv.sort
            |> lobby.std.List.map sv.toString
          ) == chain
      )
      true
    )
    (assertEq
      "List slicing, ranges, Nushell ops (prepend/append/update/sortBy/uniqueBy/chunk/window/groupBy)"
      (
        (lobby.std.List.range 1 5) == [
          1
          2
          3
          4
        ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.get 2
          ) == lobby.std.Option.Some 3
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.slice 1 3
          ) == [
            2
            3
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.tail
          ) == lobby.std.Option.Some [
            2
            3
            4
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.init
          ) == lobby.std.Option.Some [
            1
            2
            3
          ]
        &&
          (
            [
              1
              2
              5
              (throw "must not be evaluated")
            ]
            |> lobby.std.List.takeWhile (lobby.std.cmp.lt 4)
          ) == [
            1
            2
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.partition lobby.std.Int.isEven
          ) == {
            matched = [
              2
              4
            ];
            rest = [
              1
              3
            ];
          }
        &&
          (
            [
              1
              2
              5
              1
            ]
            |> lobby.std.List.dropWhile (lobby.std.cmp.lt 4)
          ) == [
            5
            1
          ]
        &&
          (
            [
              2
              3
            ]
            |> lobby.std.List.prepend 1
            |> lobby.std.List.append 4
          ) == [
            1
            2
            3
            4
          ]
        &&
          (
            [
              10
              20
              30
            ]
            |> lobby.std.List.update 1 (lobby.std.Int.add 5)
          ) == [
            10
            25
            30
          ]
        &&
          (
            [
              1
              2
              3
            ]
            |> lobby.std.List.zipWith lobby.std.Int.add [
              10
              20
            ]
          ) == [
            11
            22
          ]
        &&
          (
            [
              1
              2
              3
            ]
            |> lobby.std.List.intersperse 0
          ) == [
            1
            0
            2
            0
            3
          ]
        &&
          (
            [
              1
              2
              3
              4
              5
            ]
            |> lobby.std.List.chunk 2
          ) == [
            [
              1
              2
            ]
            [
              3
              4
            ]
            [ 5 ]
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.window 2
          ) == [
            [
              1
              2
            ]
            [
              2
              3
            ]
            [
              3
              4
            ]
          ]
        &&
          (
            [
              1
              2
              3
              4
            ]
            |> lobby.std.List.count lobby.std.Int.isEven
          ) == 2
        &&
          (
            [
              {
                k = "b";
                v = 1;
              }
              {
                k = "a";
                v = 2;
              }
              {
                k = "a";
                v = 3;
              }
            ]
            |> lobby.std.List.sortByKey (x: x.k)
            |> lobby.std.List.uniqueByKey (x: x.k)
            |> lobby.std.List.map (x: x.v)
          ) == [
            2
            1
          ]
        && (
          let
            L = lobby.std.List;
            recs = [
              {
                k = 2;
                id = "b";
              }
              {
                k = 1;
                id = "a1";
              }
              {
                k = 1;
                id = "a2";
              }
              {
                k = 3;
                id = "c";
              }
            ];
          in
          (
            [
              3
              1
              2
            ]
            |> L.sort
          ) == [
            1
            2
            3
          ]
          &&
            (
              [
                3
                1
                2
              ]
              |> L.sortBy (a: b: a > b)
            ) == [
              3
              2
              1
            ]
          && (
            [
              1
              1
              2
              3
            ]
            |> L.isSorted
          )
          && !(
            [
              1
              3
              2
            ]
            |> L.isSorted
          )
          && ([ ] |> L.isSorted)
          && (
            [
              3
              2
              2
              1
            ]
            |> L.isSortedBy (a: b: a > b)
          )
          && (recs |> L.sortByKey (x: x.k) |> L.isSortedByKey (x: x.k))
          &&
            (
              [
                3
                1
                2
              ]
              |> L.min
            ) == lobby.std.Option.Some 1
          &&
            (
              [
                3
                1
                2
              ]
              |> L.max
            ) == lobby.std.Option.Some 3
          && ([ ] |> L.min) == lobby.std.Option.None
          && ([ ] |> L.max) == lobby.std.Option.None
          &&
            (
              [
                3
                1
                2
              ]
              |> L.min'
            ) == 1
          &&
            (
              [
                3
                1
                2
              ]
              |> L.max'
            ) == 3
          && !(builtins.tryEval ([ ] |> L.min')).success
          && !(builtins.tryEval ([ ] |> L.max')).success
          &&
            (recs |> L.minBy (a: b: a.k < b.k) |> lobby.std.Option.map (x: x.id)) == lobby.std.Option.Some "a1"
          && (recs |> L.minByKey (x: x.k) |> lobby.std.Option.map (x: x.id)) == lobby.std.Option.Some "a1"
          && (recs |> L.maxByKey (x: x.k) |> lobby.std.Option.map (x: x.id)) == lobby.std.Option.Some "c"
          &&
            (
              [
                1
                1
                2
                2
                2
                1
              ]
              |> L.dedup
            ) == [
              1
              2
              1
            ]
          &&
            (
              [
                "a"
                "A"
                "b"
                "a"
              ]
              |> L.dedupBy (a: b: (a |> lobby.std.String.toLower) == (b |> lobby.std.String.toLower))
            ) == [
              "a"
              "b"
              "a"
            ]
          &&
            (recs |> L.dedupByKey (x: x.k) |> L.map (x: x.id)) == [
              "b"
              "a1"
              "c"
            ]
          &&
            (
              [
                "a"
                "b"
                "A"
                "B"
              ]
              |> L.uniqueBy (a: b: (a |> lobby.std.String.toLower) == (b |> lobby.std.String.toLower))
            ) == [
              "a"
              "b"
            ]
        )
        &&
          (
            [
              "aa"
              "b"
              "cc"
            ]
            |> lobby.std.List.groupBy (s: toString (lobby.std.String.length s))
          ) == {
            "1" = [ "b" ];
            "2" = [
              "aa"
              "cc"
            ];
          }
      )
      true
    )
    (assertEq
      "Attrs Nushell ops (select/remove/upsert/default/update/rename/merge/getPath/hasPath/mapEntries)"
      (
        let
          base = {
            a = 1;
            b = 2;
            c = 3;
          };
        in
        (lobby.std.Attrs.empty == { })
        && (lobby.std.Attrs.isEmpty { })
        && !(lobby.std.Attrs.isEmpty base)
        &&
          (
            base
            |> lobby.std.Attrs.select [
              "a"
              "c"
              "missing"
            ]
          ) == {
            a = 1;
            c = 3;
          }
        &&
          (
            base
            |> lobby.std.Attrs.upsert "d" 4
            |> lobby.std.Attrs.default "a" 99
            |> lobby.std.Attrs.default "e" 5
          ) == {
            a = 1;
            b = 2;
            c = 3;
            d = 4;
            e = 5;
          }
        &&
          (base |> lobby.std.Attrs.update "b" (lobby.std.Int.mul 10) |> lobby.std.Attrs.rename "c" "z") == {
            a = 1;
            b = 20;
            z = 3;
          }
        && (base |> lobby.std.Attrs.update "nope" lobby.std.trivial.id) == base
        && !(builtins.tryEval (base |> lobby.std.Attrs.update' "nope" lobby.std.trivial.id)).success
        && (base |> lobby.std.Attrs.get' "a") == 1
        && !(builtins.tryEval (base |> lobby.std.Attrs.get' "nope")).success
        &&
          (
            {
              a.b.c = 42;
            }
            |> lobby.std.Attrs.getPath' [
              "a"
              "b"
              "c"
            ]
          ) == 42
        && !(builtins.tryEval (
          {
            a.b = 1;
          }
          |> lobby.std.Attrs.getPath' [
            "a"
            "b"
            "c"
          ]
        )).success
        &&
          (base |> lobby.std.Attrs.merge { b = 9; }) == {
            a = 1;
            b = 9;
            c = 3;
          }
        &&
          (
            [
              { a = 1; }
              {
                a = 2;
                b = 3;
              }
              { c = 4; }
            ]
            |> lobby.std.Attrs.mergeAll
          ) == {
            a = 2;
            b = 3;
            c = 4;
          }
        && ([ ] |> lobby.std.Attrs.mergeAll) == { }
        &&
          (
            base
            |> lobby.std.Attrs.intersect {
              a = true;
              z = true;
            }
          ) == {
            a = 1;
          }
        &&
          (
            {
              a.b.c = 42;
            }
            |> lobby.std.Attrs.getPath [
              "a"
              "b"
              "c"
            ]
          ) == lobby.std.Option.Some 42
        && (base |> lobby.std.Attrs.length) == 3
        && (base |> lobby.std.Attrs.containsKey "a")
        && (base |> lobby.std.Attrs.containsValue 2)
        && !(base |> lobby.std.Attrs.containsValue 99)
        && (
          {
            a.b.c = 42;
          }
          |> lobby.std.Attrs.containsPath [
            "a"
            "b"
            "c"
          ]
        )
        && !(
          {
            a.b = 1;
          }
          |> lobby.std.Attrs.containsPath [
            "a"
            "b"
            "c"
          ]
        )
        &&
          (
            {
              a = 1;
              b = 2;
            }
            |> lobby.std.Attrs.mapEntries (
              name: value: {
                name = lobby.std.String.toUpper name;
                value = value * 10;
              }
            )
          ) == {
            A = 10;
            B = 20;
          }
      )
      true
    )
    (assertEq "Attrs.filterMap transforms & drops None entries"
      (
        {
          a = 1;
          b = 2;
          c = 3;
        }
        |> lobby.std.Attrs.filterMap (
          k: v: v |> lobby.std.cmp.gt 1 |> lobby.std.Bool.thenSome "${k}=${toString v}"
        )
      )
      {
        b = "b=2";
        c = "c=3";
      }
    )
    (assertEq "String.stripStart / stripEnd return Option<String>" (
      (
        "hello-world"
        |> lobby.std.String.stripStart "hello-"
        |> lobby.std.Option.flatMap (lobby.std.String.stripEnd "-world")
      ) == lobby.std.Option.None
    ) true)
    (assertEq "String.stripStart returns remaining string (and stripStart' unwraps/throws)" (
      ("hello-world" |> lobby.std.String.stripStart "hello-" |> lobby.std.Option.unwrap') == "world"
      && ("hello-world" |> lobby.std.String.stripStart' "hello-") == "world"
      && !(builtins.tryEval ("hello-world" |> lobby.std.String.stripStart' "nope-")).success
    ) true)
    (assertEq "List.fold strictly forces init accumulator (even on empty list)"
      (builtins.tryEval ([ ] |> lobby.std.List.fold (throw "init") (acc: x: x))).success
      false
    )
    (assertEq
      "List prime-suffix helpers (head'/last'/get'/tail'/init'/update'/chunk'/window') throw on failure"
      (
        (
          [
            1
            2
            3
          ]
          |> lobby.std.List.get' 1
        ) == 2
        && !(builtins.tryEval ([ 1 ] |> lobby.std.List.get' 5)).success
        && !(builtins.tryEval ([ ] |> lobby.std.List.head')).success
        && !(builtins.tryEval ([ ] |> lobby.std.List.tail')).success
        && !(builtins.tryEval ([ 1 ] |> lobby.std.List.update' 5 lobby.std.trivial.id)).success
        &&
          (
            [
              1
              2
            ]
            |> lobby.std.List.chunk 0
          ) == [ ]
        && !(builtins.tryEval (
          [
            1
            2
          ]
          |> lobby.std.List.chunk' 0
        )).success
      )
      true
    )
    (assertEq "String.slice uses (start, end) and clamps inverted ranges to empty" (
      ("abcdef" |> lobby.std.String.slice 1 4) == "bcd" && ("abcdef" |> lobby.std.String.slice 4 1) == ""
    ) true)
    (assertEq "String.replace replaces single string and Attrs.remove/removeMany are pipe-last" (
      ("foo-bar-foo" |> lobby.std.String.replace "foo" "baz") == "baz-bar-baz"
      &&
        (
          {
            a = 1;
            b = 2;
            c = 3;
          }
          |> lobby.std.Attrs.remove "b"
        ) == {
          a = 1;
          c = 3;
        }
      &&
        (
          {
            a = 1;
            b = 2;
            c = 3;
          }
          |> lobby.std.Attrs.removeMany [
            "a"
            "b"
          ]
        ) == {
          c = 3;
        }
    ) true)
    (assertEq "atomic ADT slot override replaces Some with None cleanly (no field-merge)" (
      dagTest.example.child.maybePort == lobby.std.Option.None
    ) true)
    (assertEq "atomic ADT slot supports resend via Option.map" (
      dagTest.example.resentOption.maybePort |> lobby.std.Option.unwrap'
    ) 8081)
    (assertEq "std.Option std.Int validates option (accepts Some int & None, rejects Some str)" (
      (lobby.std.Option.Some 7 |> lobby.std.Type.memberOf (lobby.std.Option lobby.std.Int))
      && (lobby.std.Option.None |> lobby.std.Type.memberOf (lobby.std.Option lobby.std.Int))
      && !(lobby.std.Option.Some "no" |> lobby.std.Type.memberOf (lobby.std.Option lobby.std.Int))
    ) true)
    (assertEq "std.Result std.Int std.String validates result (accepts Err str, rejects Ok str)" (
      (
        lobby.std.Result.Err "oops"
        |> lobby.std.Type.memberOf (lobby.std.Result lobby.std.Int lobby.std.String)
      )
      && !(
        lobby.std.Result.Ok "no"
        |> lobby.std.Type.memberOf (lobby.std.Result lobby.std.Int lobby.std.String)
      )
    ) true)

    # 2. Trailing-`-` parents, `resend` (undirected resend), and `self.<p>-` (directed resend)
    (assertEq "alice greeting (trailing `-` order + resend + late self)" lobby.example.alice.greeting
      "HELLO, ALICE!"
    )
    (assertEq "alice directed resend via self.z-greeter-- sees pre-loud greeting"
      lobby.example.alice.z-greeter--.greeting
      "hello, alice"
    )
    (assertEq "bob greeting (child depth automatically resends to parent)" lobby.example.bob.greeting
      ">>> HELLO, BOB! <<<"
    )
    (assertEq "charlie directed resend via self.english- + self.french-" lobby.example.charlie.greeting
      "hello, charlie / bonjour, charlie"
    )
    (assertEq "greeter trait itself stays intact (self=greeter)" lobby.example.traits.greeter.greeting
      "hello, world"
    )
    (assertEq "ambiguous unordered parents throw an error"
      (builtins.tryEval lobby.example.ambiguous.greeting).success
      false
    )
    (assertEq "ambiguous unordered resends throw an error"
      (builtins.tryEval dagTest.example.ambiguousResend.x).success
      false
    )
    (assertEq "trailing `-` ordered resends compose cleanly: (1 + 1) * 2 = 4"
      dagTest.example.orderedResend.x
      4
    )
    (assertEq "order.early cleanly yields to normal definition on a parent slot"
      dagTest.example.overriddenParent.x
      99
    )

    # 3. Trait delegation (`org.age-encryption.secret`) without polluting unrelated nodes
    (assertEq "wifi recipients resent + deduped via std.order.finalize + checked via std.contract"
      lobby.be.rgbcu.secret.wifi.recipients
      [
        "ssh-ed25519 ADMIN"
        "ssh-ed25519 PALA"
      ]
    )
    (assertEq "trait itself bridges order.early -> order.finalize -> contract cleanly"
      lobby.org.age-encryption.secret.recipients
      [ "ssh-ed25519 ADMIN" ]
    )
    (assertEq "wifi edit late-binds self" lobby.be.rgbcu.secret.wifi.edit
      "rage --decrypt [AGE-WIFI-CIPHERTEXT] --recipients ssh-ed25519 ADMIN,ssh-ed25519 PALA"
    )
    (assertEq "wifi verify late-binds std.pathOf self"
      lobby.be.rgbcu.secret.wifi.builds.org.age-encryption.verify
      "verify-secret(.be.rgbcu.secret.wifi)"
    )
    (assertEq "unrelated nixpkgs node has NO secret slots" (lobby.org.nixos.nixpkgs ? recipients) false)
    (assertEq "unrelated nixpkgs node has NO ciphertext slot" (
      lobby.org.nixos.nixpkgs ? ciphertext
    ) false)
    (assertEq "disabled secret pruned builds via std.when"
      (lobby.std.buildsOf lobby.be.rgbcu.secret.disabled)
      { }
    )

    # 4. Records and labels are the same (`ktfmt.release` + `order.after`)
    (assertEq "ktfmt.release.version overridden via order.after"
      lobby.org.kotlinlang.ktfmt.release.version
      "0.55"
    )
    (assertEq "ktfmt.release.hash preserved untouched" lobby.org.kotlinlang.ktfmt.release.hash
      "sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN"
    )
    (assertEq "ktfmt.package sees overridden version" lobby.org.kotlinlang.ktfmt.package
      "ktfmt-0.55 (sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN)"
    )

    # 5. Dual-axis `std.BUILDS` & `std.RUNS` aggregation (bootstrapped in `std.nix`!) + alias dedup
    (assertEq "all fmt builds across repo" (sorted (lobby.std.BUILDS.std.fmt { }).items) [
      "fmt-deno"
      "fmt-ktfmt-0.55"
      "fmt-nix"
      "fmt-rust"
    ])
    (assertEq "subtree-scoped builds (org.kotlinlang)"
      (lobby.std.buildsOf lobby.org.kotlinlang).std.fmt._items
      [
        "fmt-ktfmt-0.55"
      ]
    )
    (assertEq "all builds across repo (std.fmt + age verify + mounted helium)"
      (sorted (lobby.std.BUILDS { }).items)
      [
        "check-helium-1.0"
        "fmt-deno"
        "fmt-ktfmt-0.55"
        "fmt-nix"
        "fmt-rust"
        "verify-secret(.be.rgbcu.secret.wifi)"
      ]
    )
    (assertEq "update.source.flake updates nixpkgs + host helium pin (NOT /nix/store helium)"
      (sorted (lobby.std.RUNS.std.update.source.flake { }).items)
      [
        "update-ncc-helium-pin"
        "update-nixpkgs"
      ]
    )
    (assertEq "alias reachable via org.rust-lang.cargo.update"
      (lobby.std.RUNS.org.rust-lang.cargo.update { }).items
      [
        "update-cargo-lock"
      ]
    )
    (assertEq "alias reachable via std.update.source.cargo"
      (lobby.std.RUNS.std.update.source.cargo { }).items
      [
        "update-cargo-lock"
      ]
    )
    (assertEq "top-level runs deduplicates aliased update-cargo-lock"
      (sorted (lobby.std.RUNS { }).items)
      [
        "rekey-secret(.be.rgbcu.secret.wifi)"
        "update-cargo-lock"
        "update-ktfmt-from-0.55"
        "update-ncc-helium-pin"
        "update-nixpkgs"
      ]
    )

    # 6. Self-style `MOUNT` delegation via `std.fork`
    (assertEq "mounted helium delegates package and reads host lobby nixpkgs"
      lobby.computer.helium.package
      "helium-browser-1.0 (nixpkgs=08188e722768)"
    )
    (assertEq "mounted helium fork does not leak helium-internal slots into outer lobby" (
      lobby.org ? helium-internal
    ) false)
    (assertEq "mounted helium delegates builds" lobby.computer.helium.builds.std.check
      "check-helium-1.0"
    )
    (assertEq "mounted helium keeps host source" lobby.computer.helium.source.rev "deadbeef")
    (assertEq "mounted helium keeps host updater" lobby.computer.helium.runs.std.update.source.flake
      "update-ncc-helium-pin"
    )
    (assertEq "mounted helium underlying mount- still inspectable directly"
      lobby.computer.helium.mount-.runs.std.update.source.flake
      "WRONG: mutate /nix/store/fake-helium"
    )
    (assertEq "mirror slots.own shows only host-defined slots on helium"
      (sorted (lobby.std.reflect lobby.computer.helium).slots.own)
      [
        "runs"
        "source"
      ]
    )

    # 7. Systemd-style DAG ordering (`between`, cycles, `order.normal`) + lobby-bootstrapped `std.contract`
    (assertEq "merge + order.late beats normal resend" dagTest.example.child.x 42)
    (assertEq "order.between inserts infinitely without numbers" dagTest.example.betweenChain
      "start->a->mid2->mid->b"
    )
    (assertEq "order.before/after order.normal bridge cleanly without a normal def"
      dagTest.example.earlyToLate
      [
        "a"
      ]
    )
    (assertEq "cyclic ordering throws a cycle error" (builtins.tryEval dagTest.example.cycle).success
      false
    )
    (assertEq "std.contract validates int" dagTest.example.child.y 7)
    (assertEq "std.contract rejects invalid type" (builtins.tryEval dagTest.example.badType.y).success
      false
    )
    (assertEq "bare std.contract requires a value automatically (via resend)"
      (builtins.tryEval dagTest.example.missingRequired.required).success
      false
    )
    (assertEq "orthogonal _self descriptor composes _merge + _resend in one record"
      dagTest.example.combinedDescriptor
      30
    )
    (assertEq "std.Dag / std.Dag T / std.Dag.Node / std.Dag.Error validate node and error schemas" (
      let
        g = lobby.std.Dag.from {
          items = [
            "a"
            "b"
          ];
          hasEdge = u: v: u == "a" && v == "b";
        };
        bogus = {
          __type__ = "std.Dag";
          __value__ = 42;
        };
        cycle = lobby.std.Dag.Error.Cycle [
          "a"
          "b"
        ];
        ambig = lobby.std.Dag.Error.Ambiguous [
          1
          2
        ];
      in
      (lobby.std.Type.describe lobby.std.Dag == "std.Dag")
      && (lobby.std.Type.describe (lobby.std.Dag lobby.std.String) == "std.Dag<std.String>")
      && (g |> lobby.std.Type.memberOf lobby.std.Dag)
      && (g |> lobby.std.Type.memberOf (lobby.std.Dag lobby.std.String))
      && !(g |> lobby.std.Type.memberOf (lobby.std.Dag lobby.std.Int))
      && !(bogus |> lobby.std.Type.memberOf lobby.std.Dag)
      && !(builtins.tryEval (bogus |> lobby.std.Dag.nodes)).success
      && (g |> lobby.std.Type.unwrap' (lobby.std.Dag lobby.std.String)) == g
      &&
        (g |> lobby.std.Dag.values) == [
          "a"
          "b"
        ]
      && (
        g
        |> lobby.std.Dag.nodes
        |> lobby.std.List.all (lobby.std.Type.memberOf (lobby.std.Dag.Node lobby.std.String))
      )
      && (lobby.std.Dag.empty |> lobby.std.Type.memberOf (lobby.std.Dag lobby.std.Int))
      && (lobby.std.Dag.empty |> lobby.std.Dag.values) == [ ]
      && (cycle |> lobby.std.Type.memberOf (lobby.std.Dag.Error lobby.std.String))
      && !(cycle |> lobby.std.Type.memberOf (lobby.std.Dag.Error lobby.std.Int))
      && (ambig |> lobby.std.Type.memberOf (lobby.std.Dag.Error lobby.std.Int))
      && !(lobby.std.Dag.Error.Cycle 42 |> lobby.std.Type.memberOf lobby.std.Dag.Error.Cycle)
    ) true)

    # 8. Orthogonal `std.doc` annotations (objects, functions, ADTs, contracts) + `std.docsOf`
    (assertEq "std.doc attaches to objects, functions, and unit ADTs without polluting runtime values" (
      (
        (lobby.std.reflect lobby.std.Int).doc
        == lobby.std.Option.Some "Signed integer type and arithmetic operations."
      )
      && (lobby.std.reflect lobby.std.Int).slots.docs.add == "Adds `y` to `x` (`x |> Int.add y`)."
      && builtins.isFunction lobby.std.Int.add
      && (10 |> lobby.std.Int.add 5) == 15
      &&
        (lobby.std.reflect lobby.example.Color).doc
        == lobby.std.Option.Some "RGB or transparent color value."
      && (lobby.std.reflect lobby.example.Color).slots.docs.Transparent == "Fully transparent color."
      && lobby.example.Color.Transparent == { __type__ = "example.Color.Transparent"; }
    ) true)
    (assertEq "empty object layer documents std.Option and std.doc + std.when false prunes cleanly" (
      let
        pruned =
          lobby
          |> lobby.std.fork (
            lobby.std.object (
              { std, ... }:
              {
                example.prunedTest.a = std.doc "Pruned slot" <| std.when false 1;
                example.prunedTest.b = std.doc "Kept slot" <| std.when true 2;
              }
            )
          );
      in
      (lobby.std.reflect lobby.std.Option).doc
      == lobby.std.Option.Some "Optional value (`std.Option.Some` or `std.Option.None`), callable as `std.Option T`."
      && !(lobby.std.Option ? _doc)
      && !(pruned.std.reflect pruned.example.prunedTest).slots.docs ? a
      && (pruned.std.reflect pruned.example.prunedTest).slots.docs.b == "Kept slot"
    ) true)
    (assertEq "inherited slot docs flow from trait to child while object mirror.doc stays per-object" (
      (lobby.std.reflect lobby.org.age-encryption.secret).doc
      == lobby.std.Option.Some "Reusable trait for age-encrypted secrets."
      && (lobby.std.reflect lobby.be.rgbcu.secret.wifi).doc == lobby.std.Option.None
      &&
        (lobby.std.reflect lobby.be.rgbcu.secret.wifi).slots.docs.recipients
        == "SSH public keys allowed to decrypt this secret."
    ) true)
    (assertEq "std.docsOf extracts a JSON-safe recursive documentation tree" (
      let
        colorDocs = lobby.std.docsOf lobby.example.Color;
        intDocs = lobby.std.docsOf lobby.std.Int;
      in
      colorDocs.path == ".example.Color"
      && colorDocs.doc == lobby.std.Option.Some "RGB or transparent color value."
      && colorDocs.slots.Transparent == "Fully transparent color."
      && colorDocs.children.Rgb.doc == lobby.std.Option.Some "24-bit RGB color (`{ r; g; b }`)."
      && intDocs.slots.add == "Adds `y` to `x` (`x |> Int.add y`)."
      &&
        (lobby.std.reflect lobby.std).slots.docs.doc
        == "Attaches documentation text to any value or Self object."
      && builtins.isString (builtins.toJSON (lobby.std.docsOf lobby))
    ) true)

    # 9. `std.fork` (CoW object fork, transitive ContextS lobby fork, stacked forks, & nested parent depth)
    (assertEq "std.fork on a non-root object creates a CoW child without mutating the original" (
      let
        zoe = lobby.example.alice |> lobby.std.fork { name = "zoe"; };
      in
      zoe.greeting == "HELLO, ZOE!"
      && lobby.example.alice.greeting == "HELLO, ALICE!"
      && (lobby.std.reflect zoe).slots.own == [ "name" ]
    ) true)
    (assertEq "std.fork on the root lobby propagates transitive overrides without leaking outward" (
      let
        vmLobby =
          lobby
          |> lobby.std.fork {
            org.age-encryption.secret.recipients = [ "ssh-ed25519 VM-TEST" ];
          };
      in
      vmLobby.be.rgbcu.secret.wifi.recipients == [
        "ssh-ed25519 VM-TEST"
        "ssh-ed25519 PALA"
        "ssh-ed25519 ADMIN"
      ]
      && vmLobby.std.lobby.org.age-encryption.secret.recipients == [ "ssh-ed25519 VM-TEST" ]
      &&
        lobby.be.rgbcu.secret.wifi.recipients == [
          "ssh-ed25519 ADMIN"
          "ssh-ed25519 PALA"
        ]
      && (lobby.std.reflect vmLobby.example.alice).slots.own == [ "name" ]
    ) true)
    (assertEq "stacked std.fork pipes compose resend across fork layers" (
      let
        stacked =
          lobby
          |> lobby.std.fork {
            org.kotlinlang.ktfmt.release.version = lobby.std.resend (prev: "${prev}+f1");
          }
          |> lobby.std.fork {
            org.kotlinlang.ktfmt.release.version = lobby.std.resend (prev: "${prev}+f2");
          };
      in
      stacked.org.kotlinlang.ktfmt.release.version == "0.55+f1+f2"
      &&
        stacked.org.kotlinlang.ktfmt.package
        == "ktfmt-0.55+f1+f2 (sha256-SOMEHASH-OF-0.54-WAS-NOT-OVERRIDEN)"
      && lobby.org.kotlinlang.ktfmt.release.version == "0.55"
    ) true)
    (assertEq "inherited nested object declaring its own trait- preserves parent depth cleanly" (
      let
        nested = import ./. (
          { std, ... }:
          {
            example.trait = {
              x = 1;
            };
            example.parentObj = std.object (
              { example, ... }:
              {
                sub = {
                  trait- = example.trait;
                  x = 2;
                };
              }
            );
            example.childObj = std.object (
              { example, ... }:
              {
                p- = example.parentObj;
              }
            );
          }
        );
      in
      nested.example.childObj.sub.x == 2
    ) true)
  ];
in
{
  passed = lobby.std.List.length checks;
  ok = checks |> lobby.std.List.all lobby.std.trivial.id;
}
