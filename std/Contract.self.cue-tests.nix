# Comprehensive contract test suite ported from CUE:
#   - `internal/core/subsume/value_test.go`
#   - `cue/testdata/eval/bounds.txtar` (`in.cue`, `binary.cue`, `binarystring.cue`, `bool.cue`, `kinds.cue`)
#   - `internal/core/adt/simplify.go`
{ std, org }:
let
  inherit (std) Contract test;
  inherit (std.Contract) Bound;
  Number = std.Integer |> Contract.join std.Float;
  open = fields: fields |> Contract.open;
  optionalFields =
    optional:
    Contract.Attrs {
      inherit optional;
      rest = std.Any;
    };
  closedOptionalFields = optional: Contract.Attrs { inherit optional; };
  prefix = elements: tail: Contract.List { inherit elements tail; };
in
std.test {
  cases.cue = {
    # --- Top (`_`) subsumes everything ---
    topSubsumes = {
      any = std.Any |> test.fits std.Any;
      null' = null |> test.fits std.Any;
      int' = std.Integer |> test.fits std.Any;
      one = 1 |> test.fits std.Any;
      float' = std.Float |> test.fits std.Any;
      str = "s" |> test.fits std.Any;
      emptyAttrs = { } |> test.fits std.Any;
      emptyList = [ ] |> test.fits std.Any;
      never = std.Never |> test.fits std.Any;
    };

    # --- Nothing besides Top subsumes Top ---
    nothingSubsumesTop = {
      null' = std.Any |> test.notFits null;
      int' = std.Any |> test.notFits std.Integer;
      one = std.Any |> test.notFits 1;
      float' = std.Any |> test.notFits std.Float;
      str = std.Any |> test.notFits "s";
      emptyAttrs = std.Any |> test.notFits { };
      emptyList = std.Any |> test.notFits [ ];
      never = std.Any |> test.notFits std.Never;
    };

    # --- Bottom (`_|_`) subsumes nothing except Bottom ---
    bottomSubsumesNothing = {
      null' = null |> test.notFits std.Never;
      int' = std.Integer |> test.notFits std.Never;
      one = 1 |> test.notFits std.Never;
      float' = std.Float |> test.notFits std.Never;
      str = "s" |> test.notFits std.Never;
      emptyAttrs = { } |> test.notFits std.Never;
      emptyList = [ ] |> test.notFits std.Never;
      never = std.Never |> test.fits std.Never;
    };

    # --- Everything subsumes Bottom ---
    allSubsumeBottom = {
      null' = std.Never |> test.fits null;
      int' = std.Never |> test.fits std.Integer;
      one = std.Never |> test.fits 1;
      float' = std.Never |> test.fits std.Float;
      str = std.Never |> test.fits "s";
      emptyAttrs = std.Never |> test.fits { };
      emptyList = std.Never |> test.fits [ ];
      boolTrue = std.Never |> test.fits true;
    };

    # --- Null, Bool, String scalars ---
    scalars = {
      nullNull = null |> test.fits null;
      nullType = null |> test.fits org.nixos.nix.Null;
      oneNotNull = 1 |> test.notFits null;
      nullNotOne = null |> test.notFits 1;
      trueTrue = true |> test.fits true;
      falseNotTrue = false |> test.notFits true;
      trueInBool = true |> test.fits std.Bool;
      boolNotTrue = std.Bool |> test.notFits true;
      strEq = "a" |> test.fits "a";
      strNe = "b" |> test.notFits "a";
      strInString = "a" |> test.fits std.String;
      stringNotLit = std.String |> test.notFits "a";
    };

    # --- Numbers: strict Int vs Float + user-encoded Number ---
    numbers = {
      int1 = 1 |> test.fits 1;
      float1 = 1.0 |> test.fits 1.0;
      float3 = 3.0 |> test.fits 3.0;
      intNotFloat1 = 1 |> test.notFits 1.0;
      floatNotInt1 = 1.0 |> test.notFits 1;
      floatNotInt3 = 3.0 |> test.notFits 3;
      oneInInt = 1 |> test.fits std.Integer;
      intAndOneInInt = std.Integer |> Contract.meet 1 |> test.fits std.Integer;
      floatOneInFloat = 1.0 |> test.fits std.Float;
      oneNotInFloat = 1 |> test.notFits std.Float;
      floatOneNotInInt = 1.0 |> test.notFits std.Integer;
      intInInt = std.Integer |> test.fits std.Integer;
      intInNumber = std.Integer |> test.fits Number;
      floatInNumber = std.Float |> test.fits Number;
      numberNotInInt = Number |> test.notFits std.Integer;
      numberNotInFloat = Number |> test.notFits std.Float;
      intBoundInInt = Bound.gt 0 |> test.fits std.Integer;
      intBoundRejectsFloat = 1.5 |> test.notFits (Bound.gt 0);
      floatBoundInFloat = Bound.gt 0.0 |> test.fits std.Float;
      floatBoundAcceptsFloat = 1.5 |> test.fits (Bound.gt 0.0);
      floatBoundRejectsInt = 1 |> test.notFits (Bound.gt 0.0);
    };

    # --- Disjunctions (`|`) ---
    disjunctions = {
      comm1 = 2 |> Contract.join 1 |> test.fits (1 |> Contract.join 2);
      comm2 = 1 |> Contract.join 2 |> test.fits (1 |> Contract.join 2);
      inNumber = 2 |> Contract.join 1 |> test.fits Number;
      floatBreaksInt =
        1
        |> Contract.join 2
        |> Contract.join 3.1
        |> test.notFits std.Integer;
      floatOrNumber =
        1
        |> Contract.join 2
        |> Contract.join 3.1
        |> test.fits (std.Float |> Contract.join Number);
      oneInOneOrTwo = 1 |> test.fits (1 |> Contract.join 2);
      twoInOneOrTwo = 2 |> test.fits (1 |> Contract.join 2);
      threeNotInOneOrTwo = 3 |> test.notFits (1 |> Contract.join 2);
      disjInGt5 = Bound.gt 10 |> Contract.join 8 |> test.fits (Bound.gt 5);
      disjNotInGt8 = Bound.gt 10 |> Contract.join 8 |> test.notFits (Bound.gt 8);
      meetDistributes =
        std.Integer
        |> Contract.join std.String
        |> Contract.meet (std.String |> Contract.join std.Bool)
        |> test.equiv std.String;
      subsumedBranchSimplifies =
        (1 |> Contract.join std.Integer |> Contract.describe) == "std.Integer"
        && (std.Integer |> Contract.join 1 |> Contract.describe) == "std.Integer"
        &&
          (
            1
            |> Contract.join 2
            |> Contract.join std.Integer
            |> Contract.describe
          ) == "std.Integer"
        |> test.ok;
    };

    # --- Bounds subsumption (CUE `value_test.go:420-715`) ---
    bounds = {
      gte2InGte2 = Bound.gte 2 |> test.fits (Bound.gte 2);
      gte2InGte1 = Bound.gte 2 |> test.fits (Bound.gte 1);
      gte2InGt0 = Bound.gte 2 |> test.fits (Bound.gt 0);
      gt1InGt1 = Bound.gt 1 |> test.fits (Bound.gt 1);
      gt1InGte1 = Bound.gt 1 |> test.fits (Bound.gte 1);
      gte1NotInGt1 = Bound.gte 1 |> test.notFits (Bound.gt 1);
      gte1InGte1 = Bound.gte 1 |> test.fits (Bound.gte 1);
      lt1InLt1 = Bound.lt 1 |> test.fits (Bound.lt 1);
      lt1InLte1 = Bound.lt 1 |> test.fits (Bound.lte 1);
      lte1NotInLt1 = Bound.lte 1 |> test.notFits (Bound.lt 1);
      lte1InLte1 = Bound.lte 1 |> test.fits (Bound.lte 1);

      # Discrete Int equivalence vs continuous Float distinction:
      intGt1EquivGte2 = Bound.gt 1 |> test.equiv (Bound.gte 2);
      intLt1EquivLte0 = Bound.lt 1 |> test.equiv (Bound.lte 0);
      floatGt1NotInGte2 = Bound.gt 1.0 |> test.notFits (Bound.gte 2.0);
      floatGte2InGt1 = Bound.gte 2.0 |> test.fits (Bound.gt 1.0);
      floatLt1NotInLte0 = Bound.lt 1.0 |> test.notFits (Bound.lte 0.0);

      # Not-equal bounds:
      ne1InNe1 = Bound.ne 1 |> test.fits (Bound.ne 1);
      ne2NotInNe1 = Bound.ne 2 |> test.notFits (Bound.ne 1);
      lte1NotInNe1 = Bound.lte 1 |> test.notFits (Bound.ne 1);
      lt1InNe1 = Bound.lt 1 |> test.fits (Bound.ne 1);
      gte1NotInNe1 = Bound.gte 1 |> test.notFits (Bound.ne 1);
      lte0InNe1 = Bound.lte 0 |> test.fits (Bound.ne 1);
      gte2InNe1 = Bound.gte 2 |> test.fits (Bound.ne 1);
      gt1InNe1 = Bound.gt 1 |> test.fits (Bound.ne 1);
      ne2NotInGte2 = Bound.ne 2 |> test.notFits (Bound.gte 2);
      ne2NotInGt2 = Bound.ne 2 |> test.notFits (Bound.gt 2);
      ne2NotInLt2 = Bound.ne 2 |> test.notFits (Bound.lt 2);
      ne2NotInLte2 = Bound.ne 2 |> test.notFits (Bound.lte 2);

      # Concrete values vs bounds:
      fourInLt5 = 4 |> test.fits (Bound.lt 5);
      fiveNotInLt5 = 5 |> test.notFits (Bound.lt 5);
      fiveInLte5 = 5 |> test.fits (Bound.lte 5);
      floatAboveLte5 = 5.00000001 |> test.notFits (Bound.lte 5.0);
      sixInGt5 = 6 |> test.fits (Bound.gt 5);
      fiveNotInGt5 = 5 |> test.notFits (Bound.gt 5);
      fiveInGte5 = 5 |> test.fits (Bound.gte 5);
      fourNotInGte5 = 4 |> test.notFits (Bound.gte 5);
      sixInNe5 = 6 |> test.fits (Bound.ne 5);
      fiveNotInNe5 = 5 |> test.notFits (Bound.ne 5);
      float5NotInNe5Float = 5.0 |> test.notFits (Bound.ne 5.0);
      int5NotInNe5Float = 5 |> test.notFits (Bound.ne 5.0);

      # Bool != bounds (`bounds.txtar:bool.cue`):
      boolNeTrueAcceptsFalse = false |> test.fits (Bound.ne true);
      boolNeTrueRejectsTrue = true |> test.notFits (Bound.ne true);
      boolNeFalseAcceptsTrue = true |> test.fits (Bound.ne false);
      boolNeFalseRejectsFalse = false |> test.notFits (Bound.ne false);
      boolNeBothNever = Bound.ne true |> Contract.meet (Bound.ne false) |> test.equiv std.Never;

      # Structural != bounds (`bounds.txtar:equals.cue`):
      listNeAcceptsOther =
        [
          1
          3
        ]
        |> test.fits (
          Bound.ne [
            1
            2
          ]
        );
      listNeRejectsSame =
        [
          1
          2
        ]
        |> test.notFits (
          Bound.ne [
            1
            2
          ]
        );
      listNeInList =
        Bound.ne [
          1
          2
        ]
        |> test.fits std.List;
      attrsNeAcceptsOther = { a = 2; } |> test.fits (Bound.ne { a = 1; });
      attrsNeRejectsSame = { a = 1; } |> test.notFits (Bound.ne { a = 1; });
      attrsNeInAttrs = Bound.ne { a = 1; } |> test.fits std.Attrs;

      # Regex bounds (`value_test.go:560-690`):
      matchRefl = Bound.match "foo" |> test.fits (Bound.match "foo");
      matchDiff = Bound.match "bar" |> test.notFits (Bound.match "foo");
      matchNotSub = Bound.match "foo" |> test.notFits (Bound.match "foo1");
      matchNotSup = Bound.match "foo1" |> test.notFits (Bound.match "foo");
      notMatchRefl = Bound.notMatch "foo" |> test.fits (Bound.notMatch "foo");
      notMatchDiff = Bound.notMatch "bar" |> test.notFits (Bound.notMatch "foo");
      notMatchNotSub = Bound.notMatch "foo" |> test.notFits (Bound.notMatch "foo1");
      notMatchNotSup = Bound.notMatch "foo1" |> test.notFits (Bound.notMatch "foo");
      regexDigitsOk = "123" |> test.fits (Bound.match "[0-9]{3}");
      regexDigitsBad = "1234" |> test.notFits (Bound.match "[0-9]{3}");
      regexNotDigitsOk = "1234" |> test.fits (Bound.notMatch "[0-9]{3}");
      regexNotDigitsBad = "123" |> test.notFits (Bound.notMatch "[0-9]{3}");
      regexRejectsInt = 123 |> test.notFits (Bound.match "[0-9]+");
    };

    # --- Bound simplification (`cue/testdata/eval/bounds.txtar` & `adt/simplify.go`) ---
    simplifyBounds = {
      # Same-direction tightening (`in.cue`):
      lt10AndLte5 = Bound.lt 10 |> Contract.meet (Bound.lte 5) |> test.equiv (Bound.lte 5);
      gte20AndGt20 = Bound.gte 20 |> Contract.meet (Bound.gt 20) |> test.equiv (Bound.gt 20);
      gte21AndGt20 = Bound.gte 21 |> Contract.meet (Bound.gt 20) |> test.equiv (Bound.gte 21);
      ne5AndGte5 = Bound.ne 5 |> Contract.meet (Bound.gte 5) |> test.equiv (Bound.gt 5);
      ne5AndLte5 = Bound.ne 5 |> Contract.meet (Bound.lte 5) |> test.equiv (Bound.lt 5);
      ne5AndGt4Int = Bound.ne 5 |> Contract.meet (Bound.gt 4) |> test.equiv (Bound.gt 5);
      ne5AndGt5 = Bound.ne 5 |> Contract.meet (Bound.gt 5) |> test.equiv (Bound.gt 5);
      ne5AndLt5 = Bound.ne 5 |> Contract.meet (Bound.lt 5) |> test.equiv (Bound.lt 5);

      # Incompatible integer bounds (`binary.cue:integer`):
      intLt1Gt2 = Bound.lt 1 |> Contract.meet (Bound.gt 2) |> test.equiv std.Never;
      intGt2Lt1 = Bound.gt 2 |> Contract.meet (Bound.lt 1) |> test.equiv std.Never;
      intGt2Lte1 = Bound.gt 2 |> Contract.meet (Bound.lte 1) |> test.equiv std.Never;
      intLte1Gt2 = Bound.lte 1 |> Contract.meet (Bound.gt 2) |> test.equiv std.Never;
      intGte2Lt2 = Bound.gte 2 |> Contract.meet (Bound.lt 2) |> test.equiv std.Never;
      intLt2Gte2 = Bound.lt 2 |> Contract.meet (Bound.gte 2) |> test.equiv std.Never;
      intGt2Lte2 = Bound.gt 2 |> Contract.meet (Bound.lte 2) |> test.equiv std.Never;
      intLte2Gt2 = Bound.lte 2 |> Contract.meet (Bound.gt 2) |> test.equiv std.Never;
      intGt1Lt2 = Bound.gt 1 |> Contract.meet (Bound.lt 2) |> test.equiv std.Never;
      intLt2Gt1 = Bound.lt 2 |> Contract.meet (Bound.gt 1) |> test.equiv std.Never;

      # Exact integer singleton collapse:
      intGte2Lte2 = Bound.gte 2 |> Contract.meet (Bound.lte 2) |> test.eq 2;
      intLte2Gte2 = Bound.lte 2 |> Contract.meet (Bound.gte 2) |> test.eq 2;
      intGte2Lt3 = Bound.gte 2 |> Contract.meet (Bound.lt 3) |> test.eq 2;
      intGt2Lte3 = Bound.gt 2 |> Contract.meet (Bound.lte 3) |> test.eq 3;
      intGt3Lt5 = Bound.gt 3 |> Contract.meet (Bound.lt 5) |> test.eq 4;

      # Incompatible & valid float bounds (`binary.cue:float`):
      floatLt1Gt2 = Bound.lt 1.0 |> Contract.meet (Bound.gt 2.0) |> test.equiv std.Never;
      floatGt2Lte1 = Bound.gt 2.0 |> Contract.meet (Bound.lte 1.0) |> test.equiv std.Never;
      floatGte2Lt2 = Bound.gte 2.0 |> Contract.meet (Bound.lt 2.0) |> test.equiv std.Never;
      floatGt2Lte2 = Bound.gt 2.0 |> Contract.meet (Bound.lte 2.0) |> test.equiv std.Never;
      floatGt1Lt2AllowsMid = 1.5 |> test.fits (Bound.gt 1.0 |> Contract.meet (Bound.lt 2.0));
      floatGte2Lte2 = Bound.gte 2.0 |> Contract.meet (Bound.lte 2.0) |> test.eq 2.0;

      # Incompatible & valid string bounds (`binarystring.cue`):
      strLtAGtB = Bound.lt "a" |> Contract.meet (Bound.gt "b") |> test.equiv std.Never;
      strGtBLtA = Bound.gt "b" |> Contract.meet (Bound.lt "a") |> test.equiv std.Never;
      strGtBLteA = Bound.gt "b" |> Contract.meet (Bound.lte "a") |> test.equiv std.Never;
      strGteBLtB = Bound.gte "b" |> Contract.meet (Bound.lt "b") |> test.equiv std.Never;
      strGtBLteB = Bound.gt "b" |> Contract.meet (Bound.lte "b") |> test.equiv std.Never;
      strGtALtBAllowsMid = "ab" |> test.fits (Bound.gt "a" |> Contract.meet (Bound.lt "b"));
      strGteBLteB = Bound.gte "b" |> Contract.meet (Bound.lte "b") |> test.eq "b";

      # Cross-type bound contradictions:
      intAndFloatBound = Bound.gt 0 |> Contract.meet (Bound.lt 10.0) |> test.equiv std.Never;
      intAndStrBound = Bound.gt 0 |> Contract.meet (Bound.lt "z") |> test.equiv std.Never;

      # Invalid bound operands throw (`bool.cue`, `kinds.cue`, `in.cue`):
      boolGtThrows = Bound.gt true |> test.throws;
      boolGteThrows = Bound.gte true |> test.throws;
      boolLtThrows = Bound.lt false |> test.throws;
      boolLteThrows = Bound.lte false |> test.throws;
      nullGtThrows = Bound.gt null |> test.throws;
      attrsLtThrows = Bound.lt { } |> test.throws;
      listGteThrows = Bound.gte [ ] |> test.throws;
      typeLtThrows = Bound.lt std.Integer |> test.throws;
      boundInBoundThrows = Bound.lt (Bound.lt 3) |> test.throws;
      typeNeThrows = Bound.ne std.Integer |> test.throws;
      anyNeThrows = Bound.ne std.Any |> test.throws;
      fnNeThrows = Bound.ne (value: value) |> test.throws;
      nonStringMatchThrows = Bound.match 123 |> test.throws;
    };

    # --- Conjunctions (`&`, CUE `value_test.go:713-748`) ---
    conjunctions = {
      rangeInGt0 = Bound.gte 2 |> Contract.meet (Bound.lte 100) |> test.fits (Bound.gt 0);
      rangeNotInGt0 = Bound.gte 0 |> Contract.meet (Bound.lte 100) |> test.notFits (Bound.gt 0);
      tenInRange = 10 |> test.fits (Bound.gte 0 |> Contract.meet (Bound.lte 100));
      rangeRefl =
        Bound.gte 0
        |> Contract.meet (Bound.lte 100)
        |> test.fits (Bound.gte 0 |> Contract.meet (Bound.lte 100));
      gt3NotInNe2Ne4 = Bound.gt 3 |> test.notFits (Bound.ne 2 |> Contract.meet (Bound.ne 4));
      gt5InNe2Ne4 = Bound.gt 5 |> test.fits (Bound.ne 2 |> Contract.meet (Bound.ne 4));
      narrowInWide =
        Bound.gte 0
        |> Contract.meet (Bound.lte 100)
        |> test.fits (Bound.gte 0 |> Contract.meet (Bound.lte 150));
      wideNotInNarrow =
        Bound.gte 0
        |> Contract.meet (Bound.lte 150)
        |> test.notFits (Bound.gte 0 |> Contract.meet (Bound.lte 100));
    };

    # --- Attrs: open, closed, optional fields, rest constraints (`value_test.go:318-366, 759-902, 1020-1330`) ---
    attrs = {
      openEmpty = open { } |> test.fits (open { });
      openAllowsExtra1 = open { a = 1; } |> test.fits (open { });
      openAllowsExtra2 =
        open {
          a = 1;
          b = 1;
        }
        |> test.fits (open {
          a = 1;
        });
      openNested =
        open {
          s = open {
            a = 1;
            b = 2;
          };
        }
        |> test.fits (open {
          s = open { a = 1; };
        });
      openMissingReq =
        open { }
        |> test.notFits (open {
          a = 1;
        });
      openMissingReq2 =
        open { a = 1; }
        |> test.notFits (open {
          a = 1;
          b = 1;
        });
      openMissingNested =
        open { s = open { }; }
        |> test.notFits (open {
          s = open { a = 1; };
        });

      # Optional fields:
      optNotSubsumedByOpenEmpty =
        open { }
        |> test.notFits (optionalFields {
          foo = 1;
        });
      openEmptySubsumesOpt = optionalFields { foo = 1; } |> test.fits (open { });
      reqSubsumesReq =
        open { foo = 1; }
        |> test.fits (open {
          foo = 1;
        });
      optSubsumesReq =
        open { foo = 1; }
        |> test.fits (optionalFields {
          foo = 1;
        });
      optSubsumesOpt =
        optionalFields { foo = 1; }
        |> test.fits (optionalFields {
          foo = 1;
        });
      reqNotSubsumesOpt =
        optionalFields { foo = 1; }
        |> test.notFits (open {
          foo = 1;
        });
      reqConflict =
        open { foo = 2; }
        |> test.notFits (open {
          foo = 1;
        });
      optConflictReq =
        open { foo = 2; }
        |> test.notFits (optionalFields {
          foo = 1;
        });
      optConflictOpt =
        optionalFields { foo = 2; }
        |> test.notFits (optionalFields {
          foo = 1;
        });
      reqConflictOpt =
        optionalFields { foo = 2; }
        |> test.notFits (open {
          foo = 1;
        });
      reqNumberSubsumes2 =
        open { foo = 2; }
        |> test.fits (open {
          foo = Number;
        });
      optNumberSubsumes2 =
        open { foo = 2; }
        |> test.fits (optionalFields {
          foo = Number;
        });
      optNumberSubsumesOpt2 =
        optionalFields { foo = 2; }
        |> test.fits (optionalFields {
          foo = Number;
        });
      reqNumberNotSubsumesOpt2 =
        optionalFields { foo = 2; }
        |> test.notFits (open {
          foo = Number;
        });
      req1NotSubsumesNumber =
        open { foo = Number; }
        |> test.notFits (open {
          foo = 1;
        });
      opt1NotSubsumesNumber =
        open { foo = Number; }
        |> test.notFits (optionalFields {
          foo = 1;
        });
      opt1NotSubsumesOptNumber =
        optionalFields { foo = Number; }
        |> test.notFits (optionalFields {
          foo = 1;
        });
      optTopEquivEmpty =
        open { }
        |> test.fits (optionalFields {
          foo = std.Any;
        });

      # Closed attrs (`value_test.go:1235-1315`):
      closedRejectsOpen = open { a = 1; } |> test.notFits { };
      closedRejectsExtra =
        {
          a = 1;
          b = 2;
        }
        |> test.notFits { a = std.Integer; };
      closedInOpen =
        {
          a = 1;
        }
        |> test.fits (open {
          a = 1;
        });
      closedExtraInOpen =
        {
          a = 1;
          b = 1;
        }
        |> test.fits (open {
          a = 1;
        });
      closedEmptyNotInReq =
        { }
        |> test.notFits (open {
          a = 1;
        });
      closedOptSubsumesClosedReq =
        {
          b = 1;
        }
        |> test.fits (closedOptionalFields {
          b = 1;
        });
      closedReqNotSubsumesClosedOpt = closedOptionalFields { b = 1; } |> test.notFits { b = 1; };
      openEmptySubsumesClosedEmpty = { } |> test.fits (open { });
      openEmptySubsumesClosedOpt = closedOptionalFields { foo = 1; } |> test.fits (open { });
      openOptSubsumesClosedEmpty =
        { }
        |> test.fits (optionalFields {
          foo = 1;
        });
      closedOptRejectsOtherClosedOpt =
        closedOptionalFields { bar = 1; }
        |> test.notFits (closedOptionalFields {
          foo = 1;
        });
      openOptSubsumesOtherClosedOpt =
        closedOptionalFields { bar = 1; }
        |> test.fits (optionalFields {
          foo = 1;
        });
      openOptSubsumesOtherClosedReq =
        {
          bar = 1;
        }
        |> test.fits (optionalFields {
          foo = 1;
        });
      disjClosedStruct =
        {
          a = 1;
          b = 2;
        }
        |> test.notFits ({ a = std.Integer; } |> Contract.join std.String);

      # Rest / homogeneous `std.Attrs T`:
      attrs4NotSubsumesInt = std.Attrs std.Integer |> test.notFits (std.Attrs 4);
      attrsIntSubsumes2 = std.Attrs 2 |> test.fits (std.Attrs std.Integer);
      openEmptySubsumesAttrs6 = std.Attrs 6 |> test.fits (open { });
      attrsIntSubsumesClosedReq = { foo = 1; } |> test.fits (std.Attrs std.Integer);
      attrsIntSubsumesClosedOptInt =
        closedOptionalFields { foo = std.Integer; } |> test.fits (std.Attrs std.Integer);
      attrsIntRejectsClosedOptStr =
        closedOptionalFields { foo = std.String; } |> test.notFits (std.Attrs std.Integer);
      attrsIntRefl = std.Attrs std.Integer |> test.fits (std.Attrs std.Integer);
      closedEmptyRejectsAttrsInt = std.Attrs std.Integer |> test.notFits { };
      closedARejectsAttrsInt =
        Contract.Attrs {
          fields = {
            a = 1;
          };
          rest = std.Integer;
        }
        |> test.notFits { a = 1; };
      meetOpenAttrs =
        open { a = std.Integer; }
        |> Contract.meet (open {
          b = std.String;
        })
        |> test.equiv (open {
          a = std.Integer;
          b = std.String;
        });
      meetClosedAndOpenCloses =
        {
          a = std.Integer;
        }
        |> Contract.meet (open {
          a = Bound.gt 0;
        })
        |> test.equiv { a = Bound.gt 0; };
      meetClosedMissingFieldNever =
        { a = std.Integer; } |> Contract.meet { b = std.Integer; } |> test.equiv std.Never;
      meetOptionalDropsNever =
        Contract.Attrs {
          optional = {
            a = std.Integer;
          };
          rest = std.Any;
        }
        |> Contract.meet { }
        |> test.equiv { };
    };

    # --- Lists: closed tuples, open lists, prefix + tail (`value_test.go:1160-1235, 1437-1515, 1680-1715`) ---
    lists = {
      emptyEmpty = [ ] |> test.fits [ ];
      oneOne = [ 1 ] |> test.fits [ 1 ];
      twoNotOne = [ 2 ] |> test.notFits [ 1 ];
      lenMismatch =
        [
          2
          3
        ]
        |> test.notFits [ 1 ];
      structElem = [ { b = "foo"; } ] |> test.fits [ { b = std.String; } ];
      listStructElem = [ { b = "foo"; } ] |> test.fits (std.List { b = std.String; });
      structElemReverse = [ { b = std.String; } ] |> test.notFits [ { b = "foo"; } ];
      closedRejectsOpen =
        prefix [ { b = "foo"; } ] { b = "foo"; } |> test.notFits [ { b = std.String; } ];
      prefixTypeMismatch =
        prefix [ std.Integer std.String ] std.String
        |> test.notFits (prefix [ std.Any std.Integer ] std.Any);

      openAnySubsumesEmpty = [ ] |> test.fits std.List;
      openAnyRefl = std.List |> test.fits std.List;
      emptyRejectsOpenAny = std.List |> test.notFits [ ];
      tuple2Refl = [ 2 ] |> test.fits [ 2 ];
      tupleIntSubsumes2 = [ 2 ] |> test.fits [ std.Integer ];
      tuple2NotSubsumesInt = [ std.Integer ] |> test.notFits [ 2 ];
      tupleIntRefl = [ std.Integer ] |> test.fits [ std.Integer ];
      list2SubsumesTuple2 = [ 2 ] |> test.fits (std.List 2);
      listIntSubsumesTuple2 = [ 2 ] |> test.fits (std.List std.Integer);
      list2NotSubsumesTupleInt = [ std.Integer ] |> test.notFits (std.List 2);
      listIntSubsumesTupleInt = [ std.Integer ] |> test.fits (std.List std.Integer);
      tuple2NotSubsumesList2 = std.List 2 |> test.notFits [ 2 ];
      tupleIntNotSubsumesList2 = std.List 2 |> test.notFits [ std.Integer ];
      tuple2NotSubsumesListInt = std.List std.Integer |> test.notFits [ 2 ];
      tupleIntNotSubsumesListInt = std.List std.Integer |> test.notFits [ std.Integer ];
      listIntRejectsStr = [ "foo" ] |> test.notFits (std.List std.Integer);
      tupleStrRejectsListInt = std.List std.Integer |> test.notFits [ "foo" ];

      listIntNotListStr = std.List std.String |> test.notFits (std.List std.Integer);
      prefixTailMismatch = prefix [ 1 ] std.String |> test.notFits (prefix [ 1 ] std.Integer);
      prefixAnyTailSubsumesInt = prefix [ 1 ] std.Integer |> test.fits (prefix [ 1 ] std.Any);
      prefixIntTailNotSubsumesAny = prefix [ 1 ] std.Any |> test.notFits (prefix [ 1 ] std.Integer);
      listIntSubsumesList2 = std.List 2 |> test.fits (std.List std.Integer);
      list2NotSubsumesListInt = std.List std.Integer |> test.notFits (std.List 2);
      listIntSubsumesPrefixInt = prefix [ 2 ] std.Integer |> test.fits (std.List std.Integer);
      listIntRejectsPrefixStr = prefix [ 2 ] std.String |> test.notFits (std.List std.Integer);
      disjLists =
        std.List std.Integer |> test.fits (std.List std.String |> Contract.join (std.List std.Integer));
      prefixHeterogeneous =
        [
          "head"
          1
          2
        ]
        |> test.fits (prefix [ std.String ] std.Integer);

      nonEmptyRejectsEmpty = [ ] |> test.notFits (std.List.NonEmpty std.Integer);
      nonEmptyAccepts =
        [
          1
          2
        ]
        |> test.fits (std.List.NonEmpty std.Integer);
      nonEmptyInList = std.List.NonEmpty std.Integer |> test.fits (std.List std.Integer);
      meetListAndTuple =
        std.List std.Integer
        |> Contract.meet [
          Number
          (Bound.gt 0)
        ]
        |> test.equiv [
          std.Integer
          (Bound.gt 0)
        ];
    };

    # --- Recursive / Coinductive Named Types (`value_test.go:1517-1575`) ---
    recursive =
      let
        # #A: [...#A], #B: [...#B]
        ListA = std.Function.fix (list: Contract.Named "test.ListA" (std.List list));
        ListB = std.Function.fix (list: Contract.Named "test.ListB" (std.List list));
        ListBOrInt = std.Function.fix (
          list: Contract.Named "test.ListBOrInt" (std.List (list |> Contract.join std.Integer))
        );

        # #A: [...{ x: #A }], #B: [...{ x: #B }]
        TreeA = std.Function.fix (tree: Contract.Named "test.TreeA" (std.List { x = tree; }));
        TreeB = std.Function.fix (tree: Contract.Named "test.TreeB" (std.List { x = tree; }));
        TreeBOrInt = std.Function.fix (
          tree: Contract.Named "test.TreeBOrInt" (std.List ({ x = tree; } |> Contract.join std.Integer))
        );

        # #A: { [string]: #A }, #B: { [string]: #B }
        MapA = std.Function.fix (map: Contract.Named "test.MapA" (std.Attrs map));
        MapB = std.Function.fix (map: Contract.Named "test.MapB" (std.Attrs map));
        MapBOrInt = std.Function.fix (
          map: Contract.Named "test.MapBOrInt" (std.Attrs (map |> Contract.join std.Integer))
        );

        # Mutual recursion: Even -> Odd -> Even
        Mutual = std.Function.fix (mutual: {
          A1 = Contract.Named "test.Mutual.A1" { next = mutual.A2; };
          A2 = Contract.Named "test.Mutual.A2" (
            Contract.Attrs {
              optional = {
                next = mutual.A1;
              };
            }
          );
          B1 = Contract.Named "test.Mutual.B1" { next = mutual.B2; };
          B2 = Contract.Named "test.Mutual.B2" (
            Contract.Attrs {
              optional = {
                next = mutual.B1;
              };
            }
          );
        });
      in
      {
        recListEquiv = ListA |> test.equiv ListB;
        recListSubWide = ListA |> test.fits ListBOrInt;
        recListWideNotSub = ListBOrInt |> test.notFits ListA;
        recTreeEquiv = TreeA |> test.equiv TreeB;
        recTreeSubWide = TreeA |> test.fits TreeBOrInt;
        recTreeWideNotSub = TreeBOrInt |> test.notFits TreeA;
        recMapEquiv = MapA |> test.equiv MapB;
        recMapSubWide = MapA |> test.fits MapBOrInt;
        recMapWideNotSub = MapBOrInt |> test.notFits MapA;
        mutualEquiv = Mutual.A1 |> test.equiv Mutual.B1;
        recListConcrete =
          [
            [ ]
            [ [ ] ]
          ]
          |> test.fits ListA;
        recListConcreteRejectsInt = [ [ 1 ] ] |> test.notFits ListA;
        recListWideAcceptsInt = [ [ 1 ] ] |> test.fits ListBOrInt;
        namedOrInOr =
          Contract.Named "test.IntOrStr" (std.Integer |> Contract.join std.String)
          |> test.fits (std.Integer |> Contract.join std.String);
        recWideNotInNarrowOrBool = ListBOrInt |> test.notFits (ListA |> Contract.join std.Bool);
      };
  };
}
<| { }
