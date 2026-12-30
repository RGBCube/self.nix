# Comprehensive value-lattice test suite ported from CUE:
#   - `internal/core/subsume/value_test.go`
#   - `cue/testdata/eval/bounds.txtar` (`in.cue`, `binary.cue`, `binarystring.cue`, `bool.cue`, `kinds.cue`)
#   - `internal/core/adt/simplify.go`
{ std, org, ... }:
let
  V = std.Value;
  B = V.Bound;
  T = std.test;
  Number = std.Int |> V.join std.Float;
  open = fields: fields |> V.open;
  opt =
    optional:
    V.Attrs {
      inherit optional;
      rest = std.Any;
    };
  closedOpt = optional: V.Attrs { inherit optional; };
  prefix = elems: tail: V.List { inherit elems tail; };
in
std.test.suite {
  # --- Top (`_`) subsumes everything ---
  topSubsumes = {
    any = std.Any |> T.fits std.Any;
    null' = null |> T.fits std.Any;
    int' = std.Int |> T.fits std.Any;
    one = 1 |> T.fits std.Any;
    float' = std.Float |> T.fits std.Any;
    str = "s" |> T.fits std.Any;
    emptyAttrs = { } |> T.fits std.Any;
    emptyList = [ ] |> T.fits std.Any;
    never = std.Never |> T.fits std.Any;
  };

  # --- Nothing besides Top subsumes Top ---
  nothingSubsumesTop = {
    null' = std.Any |> T.notFits null;
    int' = std.Any |> T.notFits std.Int;
    one = std.Any |> T.notFits 1;
    float' = std.Any |> T.notFits std.Float;
    str = std.Any |> T.notFits "s";
    emptyAttrs = std.Any |> T.notFits { };
    emptyList = std.Any |> T.notFits [ ];
    never = std.Any |> T.notFits std.Never;
  };

  # --- Bottom (`_|_`) subsumes nothing except Bottom ---
  bottomSubsumesNothing = {
    null' = null |> T.notFits std.Never;
    int' = std.Int |> T.notFits std.Never;
    one = 1 |> T.notFits std.Never;
    float' = std.Float |> T.notFits std.Never;
    str = "s" |> T.notFits std.Never;
    emptyAttrs = { } |> T.notFits std.Never;
    emptyList = [ ] |> T.notFits std.Never;
    never = std.Never |> T.fits std.Never;
  };

  # --- Everything subsumes Bottom ---
  allSubsumeBottom = {
    null' = std.Never |> T.fits null;
    int' = std.Never |> T.fits std.Int;
    one = std.Never |> T.fits 1;
    float' = std.Never |> T.fits std.Float;
    str = std.Never |> T.fits "s";
    emptyAttrs = std.Never |> T.fits { };
    emptyList = std.Never |> T.fits [ ];
    boolTrue = std.Never |> T.fits true;
  };

  # --- Null, Bool, String scalars ---
  scalars = {
    nullNull = null |> T.fits null;
    nullType = null |> T.fits org.nixos.nix.Null;
    oneNotNull = 1 |> T.notFits null;
    nullNotOne = null |> T.notFits 1;
    trueTrue = true |> T.fits true;
    falseNotTrue = false |> T.notFits true;
    trueInBool = true |> T.fits std.Bool;
    boolNotTrue = std.Bool |> T.notFits true;
    strEq = "a" |> T.fits "a";
    strNe = "b" |> T.notFits "a";
    strInString = "a" |> T.fits std.String;
    stringNotLit = std.String |> T.notFits "a";
  };

  # --- Numbers: strict Int vs Float + user-encoded Number ---
  numbers = {
    int1 = 1 |> T.fits 1;
    float1 = 1.0 |> T.fits 1.0;
    float3 = 3.0 |> T.fits 3.0;
    intNotFloat1 = 1 |> T.notFits 1.0;
    floatNotInt1 = 1.0 |> T.notFits 1;
    floatNotInt3 = 3.0 |> T.notFits 3;
    oneInInt = 1 |> T.fits std.Int;
    intAndOneInInt = (std.Int |> V.meet 1) |> T.fits std.Int;
    floatOneInFloat = 1.0 |> T.fits std.Float;
    oneNotInFloat = 1 |> T.notFits std.Float;
    floatOneNotInInt = 1.0 |> T.notFits std.Int;
    intInInt = std.Int |> T.fits std.Int;
    intInNumber = std.Int |> T.fits Number;
    floatInNumber = std.Float |> T.fits Number;
    numberNotInInt = Number |> T.notFits std.Int;
    numberNotInFloat = Number |> T.notFits std.Float;
    intBoundInInt = B.gt 0 |> T.fits std.Int;
    intBoundRejectsFloat = 1.5 |> T.notFits (B.gt 0);
    floatBoundInFloat = B.gt 0.0 |> T.fits std.Float;
    floatBoundAcceptsFloat = 1.5 |> T.fits (B.gt 0.0);
    floatBoundRejectsInt = 1 |> T.notFits (B.gt 0.0);
  };

  # --- Disjunctions (`|`) ---
  disjunctions = {
    comm1 = (2 |> V.join 1) |> T.fits (1 |> V.join 2);
    comm2 = (1 |> V.join 2) |> T.fits (1 |> V.join 2);
    inNumber = (2 |> V.join 1) |> T.fits Number;
    floatBreaksInt = (1 |> V.join 2 |> V.join 3.1) |> T.notFits std.Int;
    floatOrNumber = (1 |> V.join 2 |> V.join 3.1) |> T.fits (std.Float |> V.join Number);
    oneInOneOrTwo = 1 |> T.fits (1 |> V.join 2);
    twoInOneOrTwo = 2 |> T.fits (1 |> V.join 2);
    threeNotInOneOrTwo = 3 |> T.notFits (1 |> V.join 2);
    disjInGt5 = (B.gt 10 |> V.join 8) |> T.fits (B.gt 5);
    disjNotInGt8 = (B.gt 10 |> V.join 8) |> T.notFits (B.gt 8);
    meetDistributes =
      ((std.Int |> V.join std.String) |> V.meet (std.String |> V.join std.Bool)) |> T.equiv std.String;
    subsumedBranchSimplifies =
      (
        (1 |> V.join std.Int |> V.describe) == "std.Int"
        && (std.Int |> V.join 1 |> V.describe) == "std.Int"
        &&
          (
            1
            |> V.join 2
            |> V.join std.Int
            |> V.describe
          ) == "std.Int"
      )
      |> T.ok;
  };

  # --- Bounds subsumption (CUE `value_test.go:420-715`) ---
  bounds = {
    gte2InGte2 = B.gte 2 |> T.fits (B.gte 2);
    gte2InGte1 = B.gte 2 |> T.fits (B.gte 1);
    gte2InGt0 = B.gte 2 |> T.fits (B.gt 0);
    gt1InGt1 = B.gt 1 |> T.fits (B.gt 1);
    gt1InGte1 = B.gt 1 |> T.fits (B.gte 1);
    gte1NotInGt1 = B.gte 1 |> T.notFits (B.gt 1);
    gte1InGte1 = B.gte 1 |> T.fits (B.gte 1);
    lt1InLt1 = B.lt 1 |> T.fits (B.lt 1);
    lt1InLte1 = B.lt 1 |> T.fits (B.lte 1);
    lte1NotInLt1 = B.lte 1 |> T.notFits (B.lt 1);
    lte1InLte1 = B.lte 1 |> T.fits (B.lte 1);

    # Discrete Int equivalence vs continuous Float distinction:
    intGt1EquivGte2 = B.gt 1 |> T.equiv (B.gte 2);
    intLt1EquivLte0 = B.lt 1 |> T.equiv (B.lte 0);
    floatGt1NotInGte2 = B.gt 1.0 |> T.notFits (B.gte 2.0);
    floatGte2InGt1 = B.gte 2.0 |> T.fits (B.gt 1.0);
    floatLt1NotInLte0 = B.lt 1.0 |> T.notFits (B.lte 0.0);

    # Not-equal bounds:
    ne1InNe1 = B.ne 1 |> T.fits (B.ne 1);
    ne2NotInNe1 = B.ne 2 |> T.notFits (B.ne 1);
    lte1NotInNe1 = B.lte 1 |> T.notFits (B.ne 1);
    lt1InNe1 = B.lt 1 |> T.fits (B.ne 1);
    gte1NotInNe1 = B.gte 1 |> T.notFits (B.ne 1);
    lte0InNe1 = B.lte 0 |> T.fits (B.ne 1);
    gte2InNe1 = B.gte 2 |> T.fits (B.ne 1);
    gt1InNe1 = B.gt 1 |> T.fits (B.ne 1);
    ne2NotInGte2 = B.ne 2 |> T.notFits (B.gte 2);
    ne2NotInGt2 = B.ne 2 |> T.notFits (B.gt 2);
    ne2NotInLt2 = B.ne 2 |> T.notFits (B.lt 2);
    ne2NotInLte2 = B.ne 2 |> T.notFits (B.lte 2);

    # Concrete values vs bounds:
    fourInLt5 = 4 |> T.fits (B.lt 5);
    fiveNotInLt5 = 5 |> T.notFits (B.lt 5);
    fiveInLte5 = 5 |> T.fits (B.lte 5);
    floatAboveLte5 = 5.00000001 |> T.notFits (B.lte 5.0);
    sixInGt5 = 6 |> T.fits (B.gt 5);
    fiveNotInGt5 = 5 |> T.notFits (B.gt 5);
    fiveInGte5 = 5 |> T.fits (B.gte 5);
    fourNotInGte5 = 4 |> T.notFits (B.gte 5);
    sixInNe5 = 6 |> T.fits (B.ne 5);
    fiveNotInNe5 = 5 |> T.notFits (B.ne 5);
    float5NotInNe5Float = 5.0 |> T.notFits (B.ne 5.0);
    int5NotInNe5Float = 5 |> T.notFits (B.ne 5.0);

    # Bool != bounds (`bounds.txtar:bool.cue`):
    boolNeTrueAcceptsFalse = false |> T.fits (B.ne true);
    boolNeTrueRejectsTrue = true |> T.notFits (B.ne true);
    boolNeFalseAcceptsTrue = true |> T.fits (B.ne false);
    boolNeFalseRejectsFalse = false |> T.notFits (B.ne false);
    boolNeBothNever = (B.ne true |> V.meet (B.ne false)) |> T.equiv std.Never;

    # Structural != bounds (`bounds.txtar:equals.cue`):
    listNeAcceptsOther =
      [
        1
        3
      ]
      |> T.fits (
        B.ne [
          1
          2
        ]
      );
    listNeRejectsSame =
      [
        1
        2
      ]
      |> T.notFits (
        B.ne [
          1
          2
        ]
      );
    listNeInList =
      B.ne [
        1
        2
      ]
      |> T.fits std.List;
    attrsNeAcceptsOther = { a = 2; } |> T.fits (B.ne { a = 1; });
    attrsNeRejectsSame = { a = 1; } |> T.notFits (B.ne { a = 1; });
    attrsNeInAttrs = B.ne { a = 1; } |> T.fits std.Attrs;

    # Regex bounds (`value_test.go:560-690`):
    matchRefl = B.match "foo" |> T.fits (B.match "foo");
    matchDiff = B.match "bar" |> T.notFits (B.match "foo");
    matchNotSub = B.match "foo" |> T.notFits (B.match "foo1");
    matchNotSup = B.match "foo1" |> T.notFits (B.match "foo");
    notMatchRefl = B.notMatch "foo" |> T.fits (B.notMatch "foo");
    notMatchDiff = B.notMatch "bar" |> T.notFits (B.notMatch "foo");
    notMatchNotSub = B.notMatch "foo" |> T.notFits (B.notMatch "foo1");
    notMatchNotSup = B.notMatch "foo1" |> T.notFits (B.notMatch "foo");
    regexDigitsOk = "123" |> T.fits (B.match "[0-9]{3}");
    regexDigitsBad = "1234" |> T.notFits (B.match "[0-9]{3}");
    regexNotDigitsOk = "1234" |> T.fits (B.notMatch "[0-9]{3}");
    regexNotDigitsBad = "123" |> T.notFits (B.notMatch "[0-9]{3}");
    regexRejectsInt = 123 |> T.notFits (B.match "[0-9]+");
  };

  # --- Bound simplification (`cue/testdata/eval/bounds.txtar` & `adt/simplify.go`) ---
  simplifyBounds = {
    # Same-direction tightening (`in.cue`):
    lt10AndLte5 = (B.lt 10 |> V.meet (B.lte 5)) |> T.equiv (B.lte 5);
    gte20AndGt20 = (B.gte 20 |> V.meet (B.gt 20)) |> T.equiv (B.gt 20);
    gte21AndGt20 = (B.gte 21 |> V.meet (B.gt 20)) |> T.equiv (B.gte 21);
    ne5AndGte5 = (B.ne 5 |> V.meet (B.gte 5)) |> T.equiv (B.gt 5);
    ne5AndLte5 = (B.ne 5 |> V.meet (B.lte 5)) |> T.equiv (B.lt 5);
    ne5AndGt4Int = (B.ne 5 |> V.meet (B.gt 4)) |> T.equiv (B.gt 5);
    ne5AndGt5 = (B.ne 5 |> V.meet (B.gt 5)) |> T.equiv (B.gt 5);
    ne5AndLt5 = (B.ne 5 |> V.meet (B.lt 5)) |> T.equiv (B.lt 5);

    # Incompatible integer bounds (`binary.cue:integer`):
    intLt1Gt2 = (B.lt 1 |> V.meet (B.gt 2)) |> T.equiv std.Never;
    intGt2Lt1 = (B.gt 2 |> V.meet (B.lt 1)) |> T.equiv std.Never;
    intGt2Lte1 = (B.gt 2 |> V.meet (B.lte 1)) |> T.equiv std.Never;
    intLte1Gt2 = (B.lte 1 |> V.meet (B.gt 2)) |> T.equiv std.Never;
    intGte2Lt2 = (B.gte 2 |> V.meet (B.lt 2)) |> T.equiv std.Never;
    intLt2Gte2 = (B.lt 2 |> V.meet (B.gte 2)) |> T.equiv std.Never;
    intGt2Lte2 = (B.gt 2 |> V.meet (B.lte 2)) |> T.equiv std.Never;
    intLte2Gt2 = (B.lte 2 |> V.meet (B.gt 2)) |> T.equiv std.Never;
    intGt1Lt2 = (B.gt 1 |> V.meet (B.lt 2)) |> T.equiv std.Never;
    intLt2Gt1 = (B.lt 2 |> V.meet (B.gt 1)) |> T.equiv std.Never;

    # Exact integer singleton collapse:
    intGte2Lte2 = (B.gte 2 |> V.meet (B.lte 2)) |> T.eq 2;
    intLte2Gte2 = (B.lte 2 |> V.meet (B.gte 2)) |> T.eq 2;
    intGte2Lt3 = (B.gte 2 |> V.meet (B.lt 3)) |> T.eq 2;
    intGt2Lte3 = (B.gt 2 |> V.meet (B.lte 3)) |> T.eq 3;
    intGt3Lt5 = (B.gt 3 |> V.meet (B.lt 5)) |> T.eq 4;

    # Incompatible & valid float bounds (`binary.cue:float`):
    floatLt1Gt2 = (B.lt 1.0 |> V.meet (B.gt 2.0)) |> T.equiv std.Never;
    floatGt2Lte1 = (B.gt 2.0 |> V.meet (B.lte 1.0)) |> T.equiv std.Never;
    floatGte2Lt2 = (B.gte 2.0 |> V.meet (B.lt 2.0)) |> T.equiv std.Never;
    floatGt2Lte2 = (B.gt 2.0 |> V.meet (B.lte 2.0)) |> T.equiv std.Never;
    floatGt1Lt2AllowsMid = 1.5 |> T.fits (B.gt 1.0 |> V.meet (B.lt 2.0));
    floatGte2Lte2 = (B.gte 2.0 |> V.meet (B.lte 2.0)) |> T.eq 2.0;

    # Incompatible & valid string bounds (`binarystring.cue`):
    strLtAGtB = (B.lt "a" |> V.meet (B.gt "b")) |> T.equiv std.Never;
    strGtBLtA = (B.gt "b" |> V.meet (B.lt "a")) |> T.equiv std.Never;
    strGtBLteA = (B.gt "b" |> V.meet (B.lte "a")) |> T.equiv std.Never;
    strGteBLtB = (B.gte "b" |> V.meet (B.lt "b")) |> T.equiv std.Never;
    strGtBLteB = (B.gt "b" |> V.meet (B.lte "b")) |> T.equiv std.Never;
    strGtALtBAllowsMid = "ab" |> T.fits (B.gt "a" |> V.meet (B.lt "b"));
    strGteBLteB = (B.gte "b" |> V.meet (B.lte "b")) |> T.eq "b";

    # Cross-type bound contradictions:
    intAndFloatBound = (B.gt 0 |> V.meet (B.lt 10.0)) |> T.equiv std.Never;
    intAndStrBound = (B.gt 0 |> V.meet (B.lt "z")) |> T.equiv std.Never;

    # Invalid bound operands throw (`bool.cue`, `kinds.cue`, `in.cue`):
    boolGtThrows = T.throws (B.gt true);
    boolGteThrows = T.throws (B.gte true);
    boolLtThrows = T.throws (B.lt false);
    boolLteThrows = T.throws (B.lte false);
    nullGtThrows = T.throws (B.gt null);
    attrsLtThrows = T.throws (B.lt { });
    listGteThrows = T.throws (B.gte [ ]);
    typeLtThrows = T.throws (B.lt std.Int);
    boundInBoundThrows = T.throws (B.lt (B.lt 3));
    typeNeThrows = T.throws (B.ne std.Int);
    anyNeThrows = T.throws (B.ne std.Any);
    fnNeThrows = T.throws (B.ne (x: x));
    nonStringMatchThrows = T.throws (B.match 123);
  };

  # --- Conjunctions (`&`, CUE `value_test.go:713-748`) ---
  conjunctions = {
    rangeInGt0 = (B.gte 2 |> V.meet (B.lte 100)) |> T.fits (B.gt 0);
    rangeNotInGt0 = (B.gte 0 |> V.meet (B.lte 100)) |> T.notFits (B.gt 0);
    tenInRange = 10 |> T.fits (B.gte 0 |> V.meet (B.lte 100));
    rangeRefl = (B.gte 0 |> V.meet (B.lte 100)) |> T.fits (B.gte 0 |> V.meet (B.lte 100));
    gt3NotInNe2Ne4 = B.gt 3 |> T.notFits (B.ne 2 |> V.meet (B.ne 4));
    gt5InNe2Ne4 = B.gt 5 |> T.fits (B.ne 2 |> V.meet (B.ne 4));
    narrowInWide = (B.gte 0 |> V.meet (B.lte 100)) |> T.fits (B.gte 0 |> V.meet (B.lte 150));
    wideNotInNarrow = (B.gte 0 |> V.meet (B.lte 150)) |> T.notFits (B.gte 0 |> V.meet (B.lte 100));
  };

  # --- Attrs: open, closed, optional fields, rest constraints (`value_test.go:318-366, 759-902, 1020-1330`) ---
  attrs = {
    openEmpty = open { } |> T.fits (open { });
    openAllowsExtra1 = open { a = 1; } |> T.fits (open { });
    openAllowsExtra2 =
      open {
        a = 1;
        b = 1;
      }
      |> T.fits (open {
        a = 1;
      });
    openNested =
      open {
        s = open {
          a = 1;
          b = 2;
        };
      }
      |> T.fits (open {
        s = open { a = 1; };
      });
    openMissingReq =
      open { }
      |> T.notFits (open {
        a = 1;
      });
    openMissingReq2 =
      open { a = 1; }
      |> T.notFits (open {
        a = 1;
        b = 1;
      });
    openMissingNested =
      open { s = open { }; }
      |> T.notFits (open {
        s = open { a = 1; };
      });

    # Optional fields:
    optNotSubsumedByOpenEmpty =
      open { }
      |> T.notFits (opt {
        foo = 1;
      });
    openEmptySubsumesOpt = opt { foo = 1; } |> T.fits (open { });
    reqSubsumesReq =
      open { foo = 1; }
      |> T.fits (open {
        foo = 1;
      });
    optSubsumesReq =
      open { foo = 1; }
      |> T.fits (opt {
        foo = 1;
      });
    optSubsumesOpt =
      opt { foo = 1; }
      |> T.fits (opt {
        foo = 1;
      });
    reqNotSubsumesOpt =
      opt { foo = 1; }
      |> T.notFits (open {
        foo = 1;
      });
    reqConflict =
      open { foo = 2; }
      |> T.notFits (open {
        foo = 1;
      });
    optConflictReq =
      open { foo = 2; }
      |> T.notFits (opt {
        foo = 1;
      });
    optConflictOpt =
      opt { foo = 2; }
      |> T.notFits (opt {
        foo = 1;
      });
    reqConflictOpt =
      opt { foo = 2; }
      |> T.notFits (open {
        foo = 1;
      });
    reqNumberSubsumes2 =
      open { foo = 2; }
      |> T.fits (open {
        foo = Number;
      });
    optNumberSubsumes2 =
      open { foo = 2; }
      |> T.fits (opt {
        foo = Number;
      });
    optNumberSubsumesOpt2 =
      opt { foo = 2; }
      |> T.fits (opt {
        foo = Number;
      });
    reqNumberNotSubsumesOpt2 =
      opt { foo = 2; }
      |> T.notFits (open {
        foo = Number;
      });
    req1NotSubsumesNumber =
      open { foo = Number; }
      |> T.notFits (open {
        foo = 1;
      });
    opt1NotSubsumesNumber =
      open { foo = Number; }
      |> T.notFits (opt {
        foo = 1;
      });
    opt1NotSubsumesOptNumber =
      opt { foo = Number; }
      |> T.notFits (opt {
        foo = 1;
      });
    optTopEquivEmpty =
      open { }
      |> T.fits (opt {
        foo = std.Any;
      });

    # Closed attrs (`value_test.go:1235-1315`):
    closedRejectsOpen = open { a = 1; } |> T.notFits { };
    closedRejectsExtra =
      {
        a = 1;
        b = 2;
      }
      |> T.notFits { a = std.Int; };
    closedInOpen =
      {
        a = 1;
      }
      |> T.fits (open {
        a = 1;
      });
    closedExtraInOpen =
      {
        a = 1;
        b = 1;
      }
      |> T.fits (open {
        a = 1;
      });
    closedEmptyNotInReq =
      { }
      |> T.notFits (open {
        a = 1;
      });
    closedOptSubsumesClosedReq =
      {
        b = 1;
      }
      |> T.fits (closedOpt {
        b = 1;
      });
    closedReqNotSubsumesClosedOpt = closedOpt { b = 1; } |> T.notFits { b = 1; };
    openEmptySubsumesClosedEmpty = { } |> T.fits (open { });
    openEmptySubsumesClosedOpt = closedOpt { foo = 1; } |> T.fits (open { });
    openOptSubsumesClosedEmpty =
      { }
      |> T.fits (opt {
        foo = 1;
      });
    closedOptRejectsOtherClosedOpt =
      closedOpt { bar = 1; }
      |> T.notFits (closedOpt {
        foo = 1;
      });
    openOptSubsumesOtherClosedOpt =
      closedOpt { bar = 1; }
      |> T.fits (opt {
        foo = 1;
      });
    openOptSubsumesOtherClosedReq =
      {
        bar = 1;
      }
      |> T.fits (opt {
        foo = 1;
      });
    disjClosedStruct =
      {
        a = 1;
        b = 2;
      }
      |> T.notFits ({ a = std.Int; } |> V.join std.String);

    # Rest / homogeneous `std.Attrs T`:
    attrs4NotSubsumesInt = std.Attrs std.Int |> T.notFits (std.Attrs 4);
    attrsIntSubsumes2 = std.Attrs 2 |> T.fits (std.Attrs std.Int);
    openEmptySubsumesAttrs6 = std.Attrs 6 |> T.fits (open { });
    attrsIntSubsumesClosedReq = { foo = 1; } |> T.fits (std.Attrs std.Int);
    attrsIntSubsumesClosedOptInt = closedOpt { foo = std.Int; } |> T.fits (std.Attrs std.Int);
    attrsIntRejectsClosedOptStr = closedOpt { foo = std.String; } |> T.notFits (std.Attrs std.Int);
    attrsIntRefl = std.Attrs std.Int |> T.fits (std.Attrs std.Int);
    closedEmptyRejectsAttrsInt = std.Attrs std.Int |> T.notFits { };
    closedARejectsAttrsInt =
      V.Attrs {
        fields = {
          a = 1;
        };
        rest = std.Int;
      }
      |> T.notFits { a = 1; };
    meetOpenAttrs =
      (
        open { a = std.Int; }
        |> V.meet (open {
          b = std.String;
        })
      )
      |> T.equiv (open {
        a = std.Int;
        b = std.String;
      });
    meetClosedAndOpenCloses =
      (
        {
          a = std.Int;
        }
        |> V.meet (open {
          a = B.gt 0;
        })
      )
      |> T.equiv { a = B.gt 0; };
    meetClosedMissingFieldNever = ({ a = std.Int; } |> V.meet { b = std.Int; }) |> T.equiv std.Never;
    meetOptionalDropsNever =
      (
        V.Attrs {
          optional = {
            a = std.Int;
          };
          rest = std.Any;
        }
        |> V.meet { }
      )
      |> T.equiv { };
  };

  # --- Lists: closed tuples, open lists, prefix + tail (`value_test.go:1160-1235, 1437-1515, 1680-1715`) ---
  lists = {
    emptyEmpty = [ ] |> T.fits [ ];
    oneOne = [ 1 ] |> T.fits [ 1 ];
    twoNotOne = [ 2 ] |> T.notFits [ 1 ];
    lenMismatch =
      [
        2
        3
      ]
      |> T.notFits [ 1 ];
    structElem = [ { b = "foo"; } ] |> T.fits [ { b = std.String; } ];
    listStructElem = [ { b = "foo"; } ] |> T.fits (std.List { b = std.String; });
    structElemReverse = [ { b = std.String; } ] |> T.notFits [ { b = "foo"; } ];
    closedRejectsOpen = prefix [ { b = "foo"; } ] { b = "foo"; } |> T.notFits [ { b = std.String; } ];
    prefixTypeMismatch =
      prefix [ std.Int std.String ] std.String |> T.notFits (prefix [ std.Any std.Int ] std.Any);

    openAnySubsumesEmpty = [ ] |> T.fits std.List;
    openAnyRefl = std.List |> T.fits std.List;
    emptyRejectsOpenAny = std.List |> T.notFits [ ];
    tuple2Refl = [ 2 ] |> T.fits [ 2 ];
    tupleIntSubsumes2 = [ 2 ] |> T.fits [ std.Int ];
    tuple2NotSubsumesInt = [ std.Int ] |> T.notFits [ 2 ];
    tupleIntRefl = [ std.Int ] |> T.fits [ std.Int ];
    list2SubsumesTuple2 = [ 2 ] |> T.fits (std.List 2);
    listIntSubsumesTuple2 = [ 2 ] |> T.fits (std.List std.Int);
    list2NotSubsumesTupleInt = [ std.Int ] |> T.notFits (std.List 2);
    listIntSubsumesTupleInt = [ std.Int ] |> T.fits (std.List std.Int);
    tuple2NotSubsumesList2 = std.List 2 |> T.notFits [ 2 ];
    tupleIntNotSubsumesList2 = std.List 2 |> T.notFits [ std.Int ];
    tuple2NotSubsumesListInt = std.List std.Int |> T.notFits [ 2 ];
    tupleIntNotSubsumesListInt = std.List std.Int |> T.notFits [ std.Int ];
    listIntRejectsStr = [ "foo" ] |> T.notFits (std.List std.Int);
    tupleStrRejectsListInt = std.List std.Int |> T.notFits [ "foo" ];

    listIntNotListStr = std.List std.String |> T.notFits (std.List std.Int);
    prefixTailMismatch = prefix [ 1 ] std.String |> T.notFits (prefix [ 1 ] std.Int);
    prefixAnyTailSubsumesInt = prefix [ 1 ] std.Int |> T.fits (prefix [ 1 ] std.Any);
    prefixIntTailNotSubsumesAny = prefix [ 1 ] std.Any |> T.notFits (prefix [ 1 ] std.Int);
    listIntSubsumesList2 = std.List 2 |> T.fits (std.List std.Int);
    list2NotSubsumesListInt = std.List std.Int |> T.notFits (std.List 2);
    listIntSubsumesPrefixInt = prefix [ 2 ] std.Int |> T.fits (std.List std.Int);
    listIntRejectsPrefixStr = prefix [ 2 ] std.String |> T.notFits (std.List std.Int);
    disjLists = std.List std.Int |> T.fits (std.List std.String |> V.join (std.List std.Int));
    prefixHeterogeneous =
      [
        "head"
        1
        2
      ]
      |> T.fits (prefix [ std.String ] std.Int);

    nonEmptyRejectsEmpty = [ ] |> T.notFits (std.List.NonEmpty std.Int);
    nonEmptyAccepts =
      [
        1
        2
      ]
      |> T.fits (std.List.NonEmpty std.Int);
    nonEmptyInList = std.List.NonEmpty std.Int |> T.fits (std.List std.Int);
    meetListAndTuple =
      (
        std.List std.Int
        |> V.meet [
          Number
          (B.gt 0)
        ]
      )
      |> T.equiv [
        std.Int
        (B.gt 0)
      ];
  };

  # --- Recursive / Coinductive Named Types (`value_test.go:1517-1575`) ---
  recursive =
    let
      # #A: [...#A], #B: [...#B]
      ListA = std.Function.fix (A: V.Named "test.ListA" (std.List A));
      ListB = std.Function.fix (B': V.Named "test.ListB" (std.List B'));
      ListBOrInt = std.Function.fix (B': V.Named "test.ListBOrInt" (std.List (B' |> V.join std.Int)));

      # #A: [...{ x: #A }], #B: [...{ x: #B }]
      TreeA = std.Function.fix (A: V.Named "test.TreeA" (std.List { x = A; }));
      TreeB = std.Function.fix (B': V.Named "test.TreeB" (std.List { x = B'; }));
      TreeBOrInt = std.Function.fix (
        B': V.Named "test.TreeBOrInt" (std.List ({ x = B'; } |> V.join std.Int))
      );

      # #A: { [string]: #A }, #B: { [string]: #B }
      MapA = std.Function.fix (A: V.Named "test.MapA" (std.Attrs A));
      MapB = std.Function.fix (B': V.Named "test.MapB" (std.Attrs B'));
      MapBOrInt = std.Function.fix (B': V.Named "test.MapBOrInt" (std.Attrs (B' |> V.join std.Int)));

      # Mutual recursion: Even -> Odd -> Even
      Mutual = std.Function.fix (m: {
        A1 = V.Named "test.Mutual.A1" { next = m.A2; };
        A2 = V.Named "test.Mutual.A2" (
          V.Attrs {
            optional = {
              next = m.A1;
            };
          }
        );
        B1 = V.Named "test.Mutual.B1" { next = m.B2; };
        B2 = V.Named "test.Mutual.B2" (
          V.Attrs {
            optional = {
              next = m.B1;
            };
          }
        );
      });
    in
    {
      recListEquiv = ListA |> T.equiv ListB;
      recListSubWide = ListA |> T.fits ListBOrInt;
      recListWideNotSub = ListBOrInt |> T.notFits ListA;
      recTreeEquiv = TreeA |> T.equiv TreeB;
      recTreeSubWide = TreeA |> T.fits TreeBOrInt;
      recTreeWideNotSub = TreeBOrInt |> T.notFits TreeA;
      recMapEquiv = MapA |> T.equiv MapB;
      recMapSubWide = MapA |> T.fits MapBOrInt;
      recMapWideNotSub = MapBOrInt |> T.notFits MapA;
      mutualEquiv = Mutual.A1 |> T.equiv Mutual.B1;
      recListConcrete =
        [
          [ ]
          [ [ ] ]
        ]
        |> T.fits ListA;
      recListConcreteRejectsInt = [ [ 1 ] ] |> T.notFits ListA;
      recListWideAcceptsInt = [ [ 1 ] ] |> T.fits ListBOrInt;
      namedOrInOr =
        V.Named "test.IntOrStr" (std.Int |> V.join std.String) |> T.fits (std.Int |> V.join std.String);
      recWideNotInNarrowOrBool = ListBOrInt |> T.notFits (ListA |> V.join std.Bool);
    };
}
<| { }
