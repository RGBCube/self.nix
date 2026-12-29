{ std, ... }:
{
  std.Value =
    std.doc ''
      CUE-style structural value lattice (`std.Never` `⊥` ⊑ ... ⊑ `std.Any` `⊤`, conforms to `std.Lattice`) with no value/type split.

      Abstract nodes carry `{ __lattice__; }` (inherited via Self `value-` parents, tracked in `slots.dunder`), while concrete values sit directly in the lattice.
      Lattice ops: `top`, `bottom`, `lte` (`⊑`), `gte` (`⊒`), `eq` (`≡`), `meet` (`⊓`), `join` (`⊔`), `meetAll`, `joinAll`, `disjoint`, `isNever`, `isConcrete`, `isLattice`.
      Constructors: `Atom`, `Bound.{lt,lte,gt,gte,ne,match,notMatch}`, `List`, `Tuple`, `NonEmpty`, `Record`, `Struct`, `OpenStruct`, `Variant`, `Unit`, `Data`, `Singleton`, `Refine`, `Named`, `Parameterized`.
      Transforms & validation: `open`, `close`, `from`, `Abstract`, `interface`, `interfaceOf`, `implements`, `validate`, `formatError`, `check`, `check'`, `unwrap`, `unwrap'`, `describe`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        V = self;
        B = self.Bound;
      in
      std.test.suite {
        # Algebraic Lattice Laws (checked on a representative sub-lattice!)
        laws = std.test.laws std.Lattice V {
          values = [
            std.Never
            std.Any
            std.Int
            std.Float
            (std.Int |> V.join std.Float)
            std.String
            1
            "hi"
            (B.gte 0)
            (B.lte 10)
            (B.gte 0 |> V.meet (B.lte 10))
            (std.Int |> V.join std.String)
            (V.OpenStruct { a = std.Int; })
            (V.Struct { a = 1; })
          ];
        };

        # Ported from CUE `internal/core/subsume/value_test.go`!
        cue = {
          # Top subsumes everything
          topSubsumes = {
            any = std.Any |> std.test.fits std.Any;
            null' = null |> std.test.fits std.Any;
            int' = std.Int |> std.test.fits std.Any;
            one = 1 |> std.test.fits std.Any;
            float' = std.Float |> std.test.fits std.Any;
            str = "s" |> std.test.fits std.Any;
            emptyStruct = { } |> std.test.fits std.Any;
            emptyList = [ ] |> std.test.fits std.Any;
            never = std.Never |> std.test.fits std.Any;
          };

          # Nothing besides Top subsumes Top
          nothingSubsumesTop = {
            null' = std.Any |> std.test.notFits null;
            int' = std.Any |> std.test.notFits std.Int;
            one = std.Any |> std.test.notFits 1;
            float' = std.Any |> std.test.notFits std.Float;
            str = std.Any |> std.test.notFits "s";
            emptyStruct = std.Any |> std.test.notFits { };
            emptyList = std.Any |> std.test.notFits [ ];
            never = std.Any |> std.test.notFits std.Never;
          };

          # Bottom subsumes nothing except Bottom
          bottomSubsumesNothing = {
            null' = null |> std.test.notFits std.Never;
            int' = std.Int |> std.test.notFits std.Never;
            one = 1 |> std.test.notFits std.Never;
            float' = std.Float |> std.test.notFits std.Never;
            str = "s" |> std.test.notFits std.Never;
            emptyStruct = { } |> std.test.notFits std.Never;
            emptyList = [ ] |> std.test.notFits std.Never;
            never = std.Never |> std.test.fits std.Never;
          };

          # Everything subsumes Bottom
          allSubsumeBottom = {
            null' = std.Never |> std.test.fits null;
            int' = std.Never |> std.test.fits std.Int;
            one = std.Never |> std.test.fits 1;
            float' = std.Never |> std.test.fits std.Float;
            str = std.Never |> std.test.fits "s";
            emptyStruct = std.Never |> std.test.fits { };
            emptyList = std.Never |> std.test.fits [ ];
            boolTrue = std.Never |> std.test.fits true;
          };

          # Numbers: strict Int vs Float distinction (even though Nix `1 == 1.0`)
          numbers = {
            intEq = 1 |> std.test.fits 1;
            floatEq = 1.0 |> std.test.fits 1.0;
            intNotFloatLit = 1 |> std.test.notFits 1.0;
            floatNotIntLit = 1.0 |> std.test.notFits 1;
            intInInt = 1 |> std.test.fits std.Int;
            intAndOne = (std.Int |> V.meet 1) |> std.test.fits std.Int;
            floatInFloat = 1.0 |> std.test.fits std.Float;
            intNotInFloat = 1 |> std.test.notFits std.Float;
            floatNotInInt = 1.0 |> std.test.notFits std.Int;
            intBoundFitsInt = B.gt 0 |> std.test.fits std.Int;
            intBoundRejectsFloat = 1.5 |> std.test.notFits (B.gt 0);
            floatBoundFitsFloat = 1.5 |> std.test.fits (B.gt 0.0);
            floatBoundRejectsInt = 1 |> std.test.notFits (B.gt 0.0);
            userEncodedNumber =
              let
                Number = std.Int |> V.join std.Float;
              in
              ((std.Int |> V.lte Number) && (std.Float |> V.lte Number) && !(Number |> V.lte std.Int))
              |> std.test.ok;
          };

          # Bounds (CUE `value_test.go:434-530`)
          bounds = {
            gteRefl = B.gte 2 |> std.test.fits (B.gte 2);
            gteNarrow = B.gte 2 |> std.test.fits (B.gte 1);
            gteInGt = B.gte 2 |> std.test.fits (B.gt 0);
            gtRefl = B.gt 1 |> std.test.fits (B.gt 1);
            gtInGte = B.gt 1 |> std.test.fits (B.gte 1);
            gteNotInGt = B.gte 1 |> std.test.notFits (B.gt 1);
            ltRefl = B.lt 1 |> std.test.fits (B.lt 1);
            ltInLte = B.lt 1 |> std.test.fits (B.lte 1);
            lteNotInLt = B.lte 1 |> std.test.notFits (B.lt 1);
            neRefl = B.ne 1 |> std.test.fits (B.ne 1);
            neDiff = B.ne 2 |> std.test.notFits (B.ne 1);
            lteNotInNe = B.lte 1 |> std.test.notFits (B.ne 1);
            ltInNe = B.lt 1 |> std.test.fits (B.ne 1);
            gteNotInNe = B.gte 1 |> std.test.notFits (B.ne 1);
            lte0InNe1 = B.lte 0 |> std.test.fits (B.ne 1);
            gte2InNe1 = B.gte 2 |> std.test.fits (B.ne 1);
            gt1InNe1 = B.gt 1 |> std.test.fits (B.ne 1);
            neNotInGte = B.ne 2 |> std.test.notFits (B.gte 2);
            regexMatch = "abc123" |> std.test.fits (B.match "[a-z]+[0-9]+");
            regexNotMatch = "abc" |> std.test.fits (B.notMatch "[0-9]+");
            boundContradiction = (B.gt 5 |> V.meet (B.lt 3)) |> std.test.equiv std.Never;
            intGapContradiction = (B.gt 3 |> V.meet (B.lt 4)) |> std.test.equiv std.Never;
            floatGapAllowed = 3.5 |> std.test.fits (B.gt 3.0 |> V.meet (B.lt 4.0));
            intGapValid = 4 |> std.test.fits (B.gt 3 |> V.meet (B.lt 5));
          };

          # Conjunctions (CUE `value_test.go:713-748`)
          conjunctions = {
            rangeInGt0 = (B.gte 2 |> V.meet (B.lte 100)) |> std.test.fits (B.gt 0);
            rangeNotInGt0 = (B.gte 0 |> V.meet (B.lte 100)) |> std.test.notFits (B.gt 0);
            tenInRange = 10 |> std.test.fits (B.gte 0 |> V.meet (B.lte 100));
            rangeRefl = (B.gte 0 |> V.meet (B.lte 100)) |> std.test.fits (B.gte 0 |> V.meet (B.lte 100));
            gt3NotInNe2Ne4 = B.gt 3 |> std.test.notFits (B.ne 2 |> V.meet (B.ne 4));
            gt5InNe2Ne4 = B.gt 5 |> std.test.fits (B.ne 2 |> V.meet (B.ne 4));
            narrowRangeInWide =
              (B.gte 0 |> V.meet (B.lte 100)) |> std.test.fits (B.gte 0 |> V.meet (B.lte 150));
            wideRangeNotInNarrow =
              (B.gte 0 |> V.meet (B.lte 150)) |> std.test.notFits (B.gte 0 |> V.meet (B.lte 100));
          };

          # Disjunctions (CUE `value_test.go:749-758`)
          disjunctions = {
            disjInGt5 = (B.gt 10 |> V.join 8) |> std.test.fits (B.gt 5);
            disjNotInGt8 = (B.gt 10 |> V.join 8) |> std.test.notFits (B.gt 8);
            meetDistributes =
              ((std.Int |> V.join std.String) |> V.meet (std.String |> V.join std.Bool))
              |> std.test.equiv std.String;
          };

          # Structs: open, closed, optional fields, rest patterns (CUE `value_test.go:327-405, 760-1300`)
          structs = {
            openAllowsExtra =
              {
                a = 1;
                b = 2;
              }
              |> std.test.fits (V.OpenStruct { a = std.Int; });
            closedRejectsExtra =
              {
                a = 1;
                b = 2;
              }
              |> std.test.notFits (V.Struct { a = std.Int; });
            closedInOpen = V.Struct { a = std.Int; } |> std.test.fits (V.OpenStruct { a = std.Int; });
            openNotInClosed = V.OpenStruct { a = std.Int; } |> std.test.notFits (V.Struct { a = std.Int; });
            meetOpenStructs =
              (V.OpenStruct { a = std.Int; } |> V.meet (V.OpenStruct { b = std.String; }))
              |> std.test.equiv (
                V.OpenStruct {
                  a = std.Int;
                  b = std.String;
                }
              );
            optionalAbsentOk =
              {
                a = 1;
              }
              |> std.test.fits (
                V.Record {
                  fields = {
                    a = std.Int;
                  };
                  optional = {
                    b = std.String;
                  };
                }
              );
            optionalPresentChecked =
              {
                a = 1;
                b = 2;
              }
              |> std.test.notFits (
                V.Record {
                  fields = {
                    a = std.Int;
                  };
                  optional = {
                    b = std.String;
                  };
                }
              );
            optionalTopEquivalent =
              V.OpenStruct { }
              |> std.test.fits (
                V.Record {
                  optional = {
                    foo = std.Any;
                  };
                  rest = std.Option.Some std.Any;
                }
              );
            attrsIsOpenRest =
              {
                a = 1;
                b = 2;
              }
              |> std.test.fits (std.Attrs std.Int);
            closeHelper =
              {
                a = 1;
                b = 2;
              }
              |> std.test.notFits (V.OpenStruct { a = std.Int; } |> V.close);
            openHelper =
              {
                a = 1;
                b = 2;
              }
              |> std.test.fits (V.Struct { a = std.Int; } |> V.open);
            openList =
              [
                1
                "extra"
              ]
              |> std.test.fits (V.Tuple [ std.Int ] |> V.open);
            closeList =
              [
                1
                2
              ]
              |> std.test.notFits (V.List { elems = [ std.Int ]; tail = std.Option.Some std.Int; } |> V.close);
          };

          # Lists: closed tuples, open lists, prefix + tail (CUE `value_test.go:1193-1233, 1437-1510`)
          lists = {
            tupleInList =
              [
                1
                2
              ]
              |> std.test.fits (std.List std.Int);
            nonEmptyRejectsEmpty = [ ] |> std.test.notFits (V.NonEmpty std.Int);
            nonEmptyAccepts =
              [
                1
                2
              ]
              |> std.test.fits (V.NonEmpty std.Int);
            nonEmptyInList = V.NonEmpty std.Int |> std.test.fits (std.List std.Int);
            prefixTail =
              [
                "head"
                1
                2
              ]
              |> std.test.fits (
                V.List {
                  elems = [ std.String ];
                  tail = std.Option.Some std.Int;
                }
              );
            meetListAndTuple =
              (
                std.List std.Int
                |> V.meet (
                  V.Tuple [
                    (std.Int |> V.join std.Float)
                    (B.gt 0)
                  ]
                )
              )
              |> std.test.equiv (
                V.Tuple [
                  std.Int
                  (B.gt 0)
                ]
              );
          };

          # Structured validate error paths
          validatePath =
            let
              schema = V.Struct {
                server = V.Struct {
                  port = std.Int |> V.meet (B.gte 1) |> V.meet (B.lte 65535);
                };
              };
              err = { server.port = 99999; } |> V.validate schema |> std.Result.unwrapErr';
            in
            err.path
            |> std.test.eq [
              "server"
              "port"
            ];

          predicatesAndHelpers = {
            isNeverTrue = (V.isNever std.Never) |> std.test.ok;
            isNeverFalse = !(V.isNever std.Int) |> std.test.ok;
            isConcreteTrue = (V.isConcrete { a = [ 1 "hi" ]; }) |> std.test.ok;
            isConcreteFalse = !(V.isConcrete { a = std.Int; }) |> std.test.ok;
            isLatticeTrue = (V.isLattice std.Int) |> std.test.ok;
            isLatticeFalse = !(V.isLattice 42) |> std.test.ok;
            checkOk = (42 |> V.check std.Int) |> std.test.eq (std.Option.Some 42);
            checkBad = ("hi" |> V.check std.Int) |> std.test.eq std.Option.None;
            checkThrows = std.test.throws ("hi" |> V.check' std.Int);
            unwrapOk = (std.Option.Some 7 |> V.unwrap std.Option.Some) |> std.test.eq (std.Option.Some 7);
            unwrapBad = (std.Option.None |> V.unwrap std.Option.Some) |> std.test.eq std.Option.None;
            unwrapThrows = std.test.throws (std.Option.None |> V.unwrap' std.Option.Some);
          };
        };
      }
      <| { }
    );
}
