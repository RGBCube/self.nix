{ std }:
{
  define = std.metadata {
    std.document = "Marks a lambda (`self: ...`) as an open Self object definition.";
  } std.kernel.expression.define;
  resend = std.metadata {
    std.document = "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition.";
  } std.kernel.expression.resend;
  final = std.document "Marks a slot or object definition as final (forbids any child override, resend, or merge)." std.kernel.expression.final;

  metadata =
    std.kernel.expression.metadata {
      std.document = "Attaches a Self metadata definition (evaluated into the object/slot's metadata Self tree, which also holds kernel-owned `std.object.{path,slots}`) to any value or Self object; provides `of` and `of'`.";
    }
    <| (
      {
        __functor = _: std.kernel.expression.metadata;
      }
      // {
        of = std.document "Returns the metadata Self object (`Option Object`) of `value` (`None` for non-objects)." std.kernel.metadataOf;
        of' = std.document "Returns the metadata Self object of an object, throwing on non-objects." (
          value: value |> std.metadata.of |> std.Option.expect' "std.metadata.of': expected an object"
        );
      }
    );

  atom =
    std.document
      "Marks a value or lazy thunk as an indivisible atom (neither inspected for tags nor evaluated as a Self object); provides `is` and `implicit`."
      (
        {
          __functor = _: std.kernel.expression.atom;
        }
        // {
          implicit = std.document "Stage-0 implicit atom predicates (`evaluated`, `tag`, `derivation`)." std.kernel.implicitAtoms;
          is =
            std.document "Returns whether `value` matches any implicit atom predicate (`std.atom.implicit`)."
            <| std.test {
              taggedIsAtom = std.Option.None |> std.atom.is |> std.test.ok;
              objectIsAtom = std.Option |> std.atom.is |> std.test.ok;
              plainAttrsNotAtom = !({ a = 1; } |> std.atom.is) |> std.test.ok;
            }
            <| std.kernel.isAtom;
        }
      );

  merge =
    std.document ''
      Binary pipe-last merge monoid (`left |> std.merge right`, `std.merge.empty`, `std.merge.combine`, `std.merge.concat`, `std.merge.when`, `std.merge.times`).
    ''
    <| std.define (
      self:
      std.test {
        implementsReducible = self |> std.test.implements std.Reducible;
        emptyIdentity =
          (std.object {
            result = self.empty |> self 42 |> self self.empty;
          }).result
          |> std.test.eq 42;
        concatCombinesLayers =
          (std.object {
            result = self.concat [
              { first = 1; }
              { second = 2; }
            ];
          }).result
          |> ({ first, second, ... }: first + second)
          |> std.test.eq 3;
        whenFalseIsEmpty = self.when false 1 == self.empty |> std.test.ok;
      }
      <|
        std.callable self.combine
        // {
          reducible- = std.Reducible;
          empty = std.atom std.kernel.expression.empty;
          combine = std.kernel.expression.merge;
        }
    );

  object =
    std.document "Instantiates a standalone local Self root object from `definition` (zero implicit globals); provides `is`."
    <| std.test (
      let
        sandbox = std.object (
          std.define (sandbox: {
            base = std.define (self: {
              x = 1;
              rawY = 0;
              y = self.rawY |> std.Contract.check' std.Integer;
              openSlot = std.Integer;
              maybePort = std.Option.Some 8080;
              leafToObject = 42;
            });
            child = std.merge.concat [
              { base- = sandbox.base; }
              { x = std.resend (prev: prev + 10); }
              { rawY = 7; }
              # Pure Self: parent slot (even a contract!) can be freely overridden incompatibly:
              { openSlot = "anything-goes-in-self"; }
              { maybePort = std.Option.None; }
              # Object overriding a leaf parent slot must evaluate as a real Self object:
              {
                leafToObject = std.define (self: {
                  a = 10;
                  b = self.a + 5;
                });
              }
            ];
            overlaidChild = {
              base- = sandbox.base;
              x = std.resend (prev: prev + 10);
            };
            baseSub = {
              sub = {
                a = 5;
              };
            };
            unwrappedChild = {
              base- = sandbox.baseSub;
              sub = std.resend (prev: prev.a);
            };
            badValue = {
              base- = sandbox.base;
              rawY = "not-an-int";
            };
            ambiguousSibling = std.merge.concat [
              { a = 1; }
              { a = 2; }
            ];
            incompleteReducible = {
              reducible- = std.Reducible;
              combine = right: left: left + right;
            };
            incompleteChainable = {
              chainable- = std.Chainable;
              pure = value: [ value ];
            };
            metadataDoc =
              std.document "Custom doc"
              <| std.metadata { org.example.tag = "v1"; }
              <| {
                slot = std.document "Slot A" 1;
                pruned = std.document "Gone" <| std.merge.when false 2;
                nested = std.document "Nested doc" <| { value = 1; };
              };
          })
        );
        overlaid = std.object {
          base- = sandbox;
          overlaidChild.x = std.resend (std.Integer.mul 2);
        };
      in
      {
        resendChild = sandbox.child.x |> std.test.eq 11;
        overlayResend = overlaid.overlaidChild.x |> std.test.eq 22;
        templateMethodAccepts = sandbox.child.y |> std.test.eq 7;
        templateMethodRejects = sandbox.badValue.y |> std.test.throws;
        unguardedParentOverride = sandbox.child.openSlot |> std.test.eq "anything-goes-in-self";
        objectOverridesLeafParent =
          std.object.is sandbox.child.leafToObject && sandbox.child.leafToObject.b == 15 |> std.test.ok;
        resendUnwrapsChildOutOfChildren =
          let
            inherit ((std.metadata.of' sandbox.unwrappedChild).std.object) slots;
          in
          sandbox.unwrappedChild.sub == 5 && !slots.sub.child or false |> std.test.ok;
        atomicTaggedReplacement = sandbox.child.maybePort |> std.test.eq std.Option.None;
        ambiguousSiblingThrows = sandbox.ambiguousSibling.a |> std.test.throws;
        objectNotContract = !std.Contract.is std.Integer.Sum |> std.test.ok;
        incompleteReducibleFails =
          !(sandbox.incompleteReducible |> std.Contract.implements std.Reducible) |> std.test.ok;
        incompleteChainableFails =
          !(sandbox.incompleteChainable |> std.Contract.implements std.Chainable) |> std.test.ok;
        implicitAtomsPresent =
          std.object.is std.atom.implicit
          && (std.atom.implicit |> std.Attrs.containsKey "evaluated")
          && (std.atom.implicit |> std.Attrs.containsKey "tag")
          && (std.atom.implicit |> std.Attrs.containsKey "derivation")
          |> std.test.ok;
        metadataTree =
          let
            metadata = std.metadata.of' sandbox.metadataDoc;
            inherit (metadata.std.object) slots;
          in
          std.document.of sandbox.metadataDoc == std.Option.Some "Custom doc"
          && metadata.org.example.tag == "v1"
          && slots.slot.metadata.std.document == "Slot A"
          && !slots.pruned ? metadata
          # Child object metadata lives only on `child.__metadata`, not duplicated on the parent's slot entry:
          && !slots.nested ? metadata
          && slots.nested.child or false
          && std.document.of sandbox.metadataDoc.nested == std.Option.Some "Nested doc"
          |> std.test.ok;
        metadataSlotsShape =
          let
            sample = std.object (
              std.define (root: {
                base = {
                  greeting = "hi";
                  label = "base";
                  count = 1;
                };
                child = {
                  base- = root.base;
                  inline- = {
                    extra = 1;
                  };
                  __internal = {
                    value = 7;
                  };
                  __raw = std.atom {
                    raw = true;
                  };
                  name = "alice";
                  label = "child";
                  count = std.resend (prev: prev + 1);
                  nested = {
                    value = 1;
                  };
                };
                grandchild = {
                  child- = root.child;
                };
                fromOtherRoot = {
                  sub- =
                    (std.object {
                      sub = {
                        foreign = 1;
                      };
                    }).sub;
                };
                fromSameRoot = {
                  root- = root;
                };
              })
            );
            childObject = (std.metadata.of' sample.child).std.object;
            grandchildObject = (std.metadata.of' sample.grandchild).std.object;
            foreignObject = (std.metadata.of' sample.fromOtherRoot).std.object;
            sameRootObject = (std.metadata.of' sample.fromSameRoot).std.object;
          in
          childObject.slots == {
            base- = {
              target = [ "base" ];
            };
            count = {
              resent = [ [ "base" ] ];
            };
            extra = {
              inherited = [
                [
                  "child"
                  "inline-"
                ]
              ];
            };
            greeting = {
              inherited = [ [ "base" ] ];
            };
            inline- = {
              target = [
                "child"
                "inline-"
              ];
            };
            label = {
              overrides = [ [ "base" ] ];
            };
            name = { };
            nested = {
              child = true;
            };
          }
          &&
            grandchildObject.slots.extra.inherited == [
              [
                "child"
                "inline-"
              ]
            ]
          &&
            foreignObject.slots."sub-".target == [
              "fromOtherRoot"
              "sub-"
            ]
          &&
            foreignObject.slots.foreign.inherited == [
              [
                "fromOtherRoot"
                "sub-"
              ]
            ]
          && sameRootObject.slots."root-".target == [ ]
          && sample.child.inline-.extra == 1
          && sample.fromOtherRoot.sub-.foreign == 1
          &&
            (sample.child |> std.Attrs.keys) == [
              "count"
              "extra"
              "greeting"
              "label"
              "name"
              "nested"
            ]
          && std.object.is sample.child.__internal
          && sample.child.__internal.value == 7
          && !std.object.is sample.child.__raw
          && sample.child.__raw.raw
          |> std.test.ok;
        metadataObjectReflection =
          let
            objectMeta = (std.metadata.of' sandbox.metadataDoc).std.object;
          in
          (objectMeta |> std.Attrs.keys) == [
            "path"
            "slots"
          ]
          && objectMeta.path == [ "metadataDoc" ]
          |> std.test.ok;
        pathOfIsRootRelativeAndCycleFree =
          let
            sample = std.object (
              std.define (root: {
                base = {
                  value = 1;
                };
                probe = std.define (self: {
                  base- = root.base;
                  ownPath = std.Path.of' self;
                  conditional = std.merge.when (std.Path.of' self == [ "probe" ]) 42;
                  nested = std.define (nestedSelf: {
                    ownPath = std.Path.of' nestedSelf;
                  });
                });
              })
            );
          in
          std.Path.of' sample == [ ]
          && std.Path.of' sample.probe == [ "probe" ]
          && sample.probe.ownPath == [ "probe" ]
          && sample.probe.conditional == 42
          &&
            sample.probe.nested.ownPath == [
              "probe"
              "nested"
            ]
          && std.Path.of' sample.probe.base- == [ "probe" ]
          &&
            std.Path.of' (std.metadata.of' sample.probe) == [
              "probe"
              "__metadata"
            ]
          &&
            std.Path.of' std.Option == [
              "std"
              "Option"
            ]
          |> std.test.ok;
        metadataIsSealedAndDeepSeqSafe =
          let
            isolated = std.object {
              boom = throw "must not force sibling";
              child = {
                value = 42;
              };
            };
          in
          {
            metadataIsFunction = isolated.child.__metadata |> std.test.fits std.Function;
            rejectsEmptyKey = isolated.child.__metadata { } |> std.test.throws;
            rejectsForgedKey = isolated.child.__metadata { _ = _: null; } |> std.test.throws;
            rejectsFakeMetadataLambda = !std.object.is { __metadata = value: value; } |> std.test.ok;
            rejectsEchoMetadataLambda =
              !std.object.is {
                __metadata = candidate: {
                  token = candidate;
                  payload = { };
                };
              }
              |> std.test.ok;
            rejectsThrowingMetadataLambda = !std.object.is { __metadata = _: throw "boom"; } |> std.test.ok;
            metadataOfNonObjectReturnsNone = std.metadata.of 42 |> std.test.eq std.Option.None;
            metadataOfBangRejectsNonObject = 42 |> std.metadata.of' |> std.test.throws;
            documentOfNonObjectReturnsNone = std.document.of 42 |> std.test.eq std.Option.None;
            deepSeqSafe = isolated.child.value |> std.seq.deep isolated.child |> std.test.eq 42;
          };
        finalEnforcesNonOverride =
          let
            sample = std.object (
              std.define (root: {
                base = std.define (self: {
                  raw = 1;
                  validated = std.final (self.raw + 10);
                  lockedObject = std.final { a = 1; };
                  openSlot = 5;
                });
                goodChild = {
                  base- = root.base;
                  raw = 2;
                  openSlot = std.final 9;
                };
                badLeafOverride = {
                  base- = root.base;
                  validated = 999;
                };
                badResendOverride = {
                  base- = root.base;
                  validated = std.resend (prev: prev + 1);
                };
                badObjectMerge = {
                  base- = root.base;
                  lockedObject.b = 2;
                };
                badReFinal = {
                  base- = root.base;
                  validated = std.final 999;
                };
                left = {
                  base- = root.base;
                };
                right = {
                  base- = root.base;
                };
                diamond = {
                  left- = root.left;
                  right- = root.right;
                  raw = 3;
                };
                spoofedMetadata =
                  std.metadata {
                    std.object = {
                      path = [ "forged" ];
                      slots = { };
                    };
                  }
                  <| {
                    a = 1;
                  };
              })
            );
          in
          {
            templateMethodStillWorks = sample.goodChild.validated |> std.test.eq 12;
            childCanSealInheritedSlot = sample.goodChild.openSlot |> std.test.eq 9;
            diamondInheritanceAllowed = sample.diamond.validated |> std.test.eq 13;
            rejectsLeafOverride = sample.badLeafOverride.validated |> std.test.throws;
            rejectsResendOverride = sample.badResendOverride.validated |> std.test.throws;
            rejectsObjectMerge = sample.badObjectMerge.lockedObject |> std.test.throws;
            rejectsReFinalOverride = sample.badReFinal.validated |> std.test.throws;
            rejectsSpoofingKernelMetadata =
              (sample.spoofedMetadata |> std.metadata.of').std.object |> std.test.throws;
          };
        overlayReRootsScope =
          let
            base = std.object (
              std.define (root: {
                num = 1;
                read = {
                  value = root.num;
                };
              })
            );
            layer1 = std.object {
              base- = base;
              num = 10;
            };
            layer2 = std.object {
              base- = layer1;
              num = std.resend (prev: prev + 89);
            };
          in
          base.read.value == 1 && layer1.read.value == 10 && layer2.read.value == 99 |> std.test.ok;
        atomAndObjectIdempotent =
          let
            local = std.object {
              atomValue = std.atom (std.atom 42);
              lazyAtom = std.atom (throw "lazy");
              obj = std.define (
                std.define (_: {
                  value = 7;
                })
              );
            };
          in
          local.atomValue == 42 && local.obj.value == 7 && (local |> std.Attrs.containsKey "lazyAtom")
          |> std.test.ok;
        moduleScopeConfinesAmbientBuiltinsAndOperators = {
          builtinsHiddenAndAtomic =
            !std.object.is std.__builtins
            && !(std |> std.Attrs.containsKey "__builtins")
            && !(std.metadata.of' std).std.object.slots ? __builtins
            |> std.test.ok;
          ambientBuiltinsDenied = builtins.isInt |> std.test.throws;
          ambientPrimopAttrNamesDenied = __attrNames { } |> std.test.throws;
          ambientPrimopReadFileDenied = __readFile ./kernel.self.nix |> std.test.throws;
          ambientFromTomlDenied = fromTOML "" |> std.test.throws;
          ambientImportDenied = import ./kernel.self.nix |> std.test.throws;
          ambientBreakDenied = break 1 |> std.test.throws;
          ambientLessThanDenied = 1 < 2 |> std.test.throws;
          ambientMulDenied = 2 * 3 |> std.test.throws;
          ambientDivDenied = 6 / 2 |> std.test.throws;
          ambientBinarySubDenied = 5 - 2 |> std.test.throws;
          unaryNegAllowed = -5 |> std.test.eq (std.Integer.neg 5);
        };
      }
    )
    <|
      std.callable std.kernel.object
      // {
        is = std.document "Returns whether `value` is an evaluated Self object (carries valid sealed `__metadata`)." std.kernel.isObject;
      };
}
