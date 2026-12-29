{ std, ... }:
{
  std.Type =
    std.doc ''
      CUE-style structural subtyping lattice (`std.Never` `⊥` ⊑ ... ⊑ `std.Any` `⊤`, conforms to `std.Lattice`) with no value/type split.

      Every abstract node carries `{ __lattice__; }` (inherited via Self parents, tracked in `slots.dunder`), while concrete values sit directly in the lattice.
      Operations: `subtypes` (`⊑`), `supertypes` (`⊒`), `equals` (`≡`), `unify` (`⊓`), `or` (`⊔`), `disjoint`, `isNever`, `isConcrete`, `open`, `close`, `validate`, `check`, `check'`, `unwrap`, `unwrap'`, `describe`, `from`.
      Constructors: `Type name pred`, `Basic`, `Bound.{lt,lte,gt,gte,ne,match,notMatch}`, `List`, `Tuple`, `NonEmpty`, `Record`, `Struct`, `OpenStruct`, `Variant`, `Unit`, `Data`, `Singleton`, `refine`, `named`, `opaque`, `Generic`.
    ''
    <| std.object (
      { self, std, ... }:
      let
        T = self;
        B = self.Bound;
      in
      std.test.suite {
        # Algebraic Lattice Laws (checked on a representative sub-lattice!)
        laws = std.Lattice.laws T [
          std.Never
          std.Any
          std.Int
          std.Float
          std.Number
          std.String
          1
          "hi"
          (B.gte 0)
          (B.lte 10)
          (B.gte 0 |> T.unify (B.lte 10))
          (std.Int |> T.or std.String)
          (T.OpenStruct { a = std.Int; })
          (T.Struct { a = 1; })
        ];

        # Ported from CUE `internal/core/subsume/value_test.go`!
        cue = {
          # Top subsumes everything
          topSubsumes = {
            any = std.Any |> std.test.subtypes std.Any;
            null' = null |> std.test.subtypes std.Any;
            int' = std.Int |> std.test.subtypes std.Any;
            one = 1 |> std.test.subtypes std.Any;
            float' = std.Float |> std.test.subtypes std.Any;
            str = "s" |> std.test.subtypes std.Any;
            emptyStruct = { } |> std.test.subtypes std.Any;
            emptyList = [ ] |> std.test.subtypes std.Any;
            never = std.Never |> std.test.subtypes std.Any;
          };

          # Nothing besides Top subsumes Top
          nothingSubsumesTop = {
            null' = std.Any |> std.test.notSubtypes null;
            int' = std.Any |> std.test.notSubtypes std.Int;
            one = std.Any |> std.test.notSubtypes 1;
            float' = std.Any |> std.test.notSubtypes std.Float;
            str = std.Any |> std.test.notSubtypes "s";
            emptyStruct = std.Any |> std.test.notSubtypes { };
            emptyList = std.Any |> std.test.notSubtypes [ ];
            never = std.Any |> std.test.notSubtypes std.Never;
          };

          # Bottom subsumes nothing except Bottom
          bottomSubsumesNothing = {
            null' = null |> std.test.notSubtypes std.Never;
            int' = std.Int |> std.test.notSubtypes std.Never;
            one = 1 |> std.test.notSubtypes std.Never;
            float' = std.Float |> std.test.notSubtypes std.Never;
            str = "s" |> std.test.notSubtypes std.Never;
            emptyStruct = { } |> std.test.notSubtypes std.Never;
            emptyList = [ ] |> std.test.notSubtypes std.Never;
            never = std.Never |> std.test.subtypes std.Never;
          };

          # Everything subsumes Bottom
          allSubsumeBottom = {
            null' = std.Never |> std.test.subtypes null;
            int' = std.Never |> std.test.subtypes std.Int;
            one = std.Never |> std.test.subtypes 1;
            float' = std.Never |> std.test.subtypes std.Float;
            str = std.Never |> std.test.subtypes "s";
            emptyStruct = std.Never |> std.test.subtypes { };
            emptyList = std.Never |> std.test.subtypes [ ];
            boolTrue = std.Never |> std.test.subtypes true;
          };

          # Numbers: strict Int vs Float distinction (even though Nix `1 == 1.0`)
          numbers = {
            intEq = 1 |> std.test.subtypes 1;
            floatEq = 1.0 |> std.test.subtypes 1.0;
            intNotFloatLit = 1 |> std.test.notSubtypes 1.0;
            floatNotIntLit = 1.0 |> std.test.notSubtypes 1;
            intInInt = 1 |> std.test.subtypes std.Int;
            intAndOne = (std.Int |> T.unify 1) |> std.test.subtypes std.Int;
            floatInFloat = 1.0 |> std.test.subtypes std.Float;
            intNotInFloat = 1 |> std.test.notSubtypes std.Float;
            floatNotInInt = 1.0 |> std.test.notSubtypes std.Int;
            intInNumber = std.Int |> std.test.subtypes std.Number;
            floatInNumber = std.Float |> std.test.subtypes std.Number;
            numberNotInInt = std.Number |> std.test.notSubtypes std.Int;
          };

          # Bounds (CUE `value_test.go:434-530`)
          bounds = {
            gteRefl = B.gte 2 |> std.test.subtypes (B.gte 2);
            gteNarrow = B.gte 2 |> std.test.subtypes (B.gte 1);
            gteInGt = B.gte 2 |> std.test.subtypes (B.gt 0);
            gtRefl = B.gt 1 |> std.test.subtypes (B.gt 1);
            gtInGte = B.gt 1 |> std.test.subtypes (B.gte 1);
            gteNotInGt = B.gte 1 |> std.test.notSubtypes (B.gt 1);
            ltRefl = B.lt 1 |> std.test.subtypes (B.lt 1);
            ltInLte = B.lt 1 |> std.test.subtypes (B.lte 1);
            lteNotInLt = B.lte 1 |> std.test.notSubtypes (B.lt 1);
            neRefl = B.ne 1 |> std.test.subtypes (B.ne 1);
            neDiff = B.ne 2 |> std.test.notSubtypes (B.ne 1);
            lteNotInNe = B.lte 1 |> std.test.notSubtypes (B.ne 1);
            ltInNe = B.lt 1 |> std.test.subtypes (B.ne 1);
            gteNotInNe = B.gte 1 |> std.test.notSubtypes (B.ne 1);
            lte0InNe1 = B.lte 0 |> std.test.subtypes (B.ne 1);
            gte2InNe1 = B.gte 2 |> std.test.subtypes (B.ne 1);
            gt1InNe1 = B.gt 1 |> std.test.subtypes (B.ne 1);
            neNotInGte = B.ne 2 |> std.test.notSubtypes (B.gte 2);
            regexMatch = "abc123" |> std.test.subtypes (B.match "[a-z]+[0-9]+");
            regexNotMatch = "abc" |> std.test.subtypes (B.notMatch "[0-9]+");
            boundContradiction = (B.gt 5 |> T.unify (B.lt 3)) |> std.test.equiv std.Never;
            intGapContradiction = (std.Int |> T.unify (B.gt 3) |> T.unify (B.lt 4)) |> std.test.equiv std.Never;
            intGapValid = 4 |> std.test.subtypes (std.Int |> T.unify (B.gt 3) |> T.unify (B.lt 5));
          };

          # Conjunctions (CUE `value_test.go:713-748`)
          conjunctions = {
            rangeInGt0 = (B.gte 2 |> T.unify (B.lte 100)) |> std.test.subtypes (B.gt 0);
            rangeNotInGt0 = (B.gte 0 |> T.unify (B.lte 100)) |> std.test.notSubtypes (B.gt 0);
            tenInRange = 10 |> std.test.subtypes (B.gte 0 |> T.unify (B.lte 100));
            rangeRefl = (B.gte 0 |> T.unify (B.lte 100)) |> std.test.subtypes (B.gte 0 |> T.unify (B.lte 100));
            gt3NotInNe2Ne4 = B.gt 3 |> std.test.notSubtypes (B.ne 2 |> T.unify (B.ne 4));
            gt5InNe2Ne4 = B.gt 5 |> std.test.subtypes (B.ne 2 |> T.unify (B.ne 4));
            narrowRangeInWide =
              (B.gte 0 |> T.unify (B.lte 100)) |> std.test.subtypes (B.gte 0 |> T.unify (B.lte 150));
            wideRangeNotInNarrow =
              (B.gte 0 |> T.unify (B.lte 150)) |> std.test.notSubtypes (B.gte 0 |> T.unify (B.lte 100));
          };

          # Disjunctions (CUE `value_test.go:749-758`)
          disjunctions = {
            disjInGt5 = (B.gt 10 |> T.or 8) |> std.test.subtypes (B.gt 5);
            disjNotInGt8 = (B.gt 10 |> T.or 8) |> std.test.notSubtypes (B.gt 8);
            unifyDistributes =
              ((std.Int |> T.or std.String) |> T.unify (std.String |> T.or std.Bool))
              |> std.test.equiv std.String;
          };

          # Structs: open, closed, optional fields, rest patterns (CUE `value_test.go:327-405, 760-1300`)
          structs = {
            openAllowsExtra =
              {
                a = 1;
                b = 2;
              }
              |> std.test.subtypes (T.OpenStruct { a = std.Int; });
            closedRejectsExtra =
              {
                a = 1;
                b = 2;
              }
              |> std.test.notSubtypes (T.Struct { a = std.Int; });
            closedInOpen = T.Struct { a = std.Int; } |> std.test.subtypes (T.OpenStruct { a = std.Int; });
            openNotInClosed = T.OpenStruct { a = std.Int; } |> std.test.notSubtypes (T.Struct { a = std.Int; });
            unifyOpenStructs =
              (T.OpenStruct { a = std.Int; } |> T.unify (T.OpenStruct { b = std.String; }))
              |> std.test.equiv (
                T.OpenStruct {
                  a = std.Int;
                  b = std.String;
                }
              );
            optionalAbsentOk =
              {
                a = 1;
              }
              |> std.test.subtypes (
                T.Record {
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
              |> std.test.notSubtypes (
                T.Record {
                  fields = {
                    a = std.Int;
                  };
                  optional = {
                    b = std.String;
                  };
                }
              );
            optionalTopEquivalent =
              T.OpenStruct { }
              |> std.test.subtypes (
                T.Record {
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
              |> std.test.subtypes (std.Attrs std.Int);
            closeHelper =
              {
                a = 1;
                b = 2;
              }
              |> std.test.notSubtypes (T.close (T.OpenStruct { a = std.Int; }));
          };

          # Lists: closed tuples, open lists, prefix + tail (CUE `value_test.go:1193-1233, 1437-1510`)
          lists = {
            tupleInList =
              [
                1
                2
              ]
              |> std.test.subtypes (std.List std.Int);
            nonEmptyRejectsEmpty = [ ] |> std.test.notSubtypes (T.NonEmpty std.Int);
            nonEmptyAccepts =
              [
                1
                2
              ]
              |> std.test.subtypes (T.NonEmpty std.Int);
            nonEmptyInList = T.NonEmpty std.Int |> std.test.subtypes (std.List std.Int);
            prefixTail =
              [
                "head"
                1
                2
              ]
              |> std.test.subtypes (
                T.List {
                  elems = [ std.String ];
                  tail = std.Option.Some std.Int;
                }
              );
            unifyListAndTuple =
              (
                std.List std.Int
                |> T.unify (
                  T.Tuple [
                    std.Number
                    (B.gt 0)
                  ]
                )
              )
              |> std.test.equiv (
                T.Tuple [
                  std.Int
                  (std.Int |> T.unify (B.gt 0))
                ]
              );
          };

          # Structured validate error paths
          validatePath =
            let
              schema = T.Struct {
                server = T.Struct {
                  port = std.Int |> T.unify (B.gte 1) |> T.unify (B.lte 65535);
                };
              };
              err = { server.port = 99999; } |> T.validate schema |> std.Result.unwrapErr';
            in
            err.path
            |> std.test.eq [
              "server"
              "port"
            ];
        };
      }
      <| {
        top = std.Any;
        bottom = std.Never;
        meet = self.unify;
        join = self.or;
        lte = self.subtypes;
        gte = self.supertypes;
        eq = self.equals;
        meetAll = std.List.fold std.Any (acc: x: acc |> self.unify x);
        joinAll = std.List.fold std.Never (acc: x: acc |> self.or x);
      }
    );
}
