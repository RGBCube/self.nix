{ std }:
let
  sandbox = std.evaluate (
    std.object (sandbox: {
      base = std.object (self: {
        x = 1;
        rawY = 0;
        y = self.rawY |> std.Value.check' std.Integer;
        openSlot = std.Integer;
        maybePort = std.Option.Some 8080;
        leafToObject = 42;
      });
      child = std.merge.concat [
        { base- = sandbox.base; }
        { x = std.resend (prev: prev + 10); }
        { rawY = 7; }
        # Pure Self: parent slot (even a lattice schema!) can be freely overridden incompatibly:
        { openSlot = "anything-goes-in-self"; }
        { maybePort = std.Option.None; }
        # Object overriding a leaf parent slot must evaluate as a real Self object:
        {
          leafToObject = std.object (self: {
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
          pruned = std.document "Gone" <| std.when false 2;
          nested = std.document "Nested doc" <| { value = 1; };
        };
    })
  );
  overlaid = std.evaluate {
    base- = sandbox;
    overlaidChild.x = std.resend (prev: prev * 2);
  };
in
std.document ''
  Self 3.0 evaluator internals (`expression`, `isExpression`, `empty`, `object`, `module`, `merge`, `implicitAtoms`, `isObject`, `isAtom`, `mirrorOf`, `throwIf`, `renderPath`, `slot`, `definition`, `runtime`, `evaluate`).
''
<| std.test.suite {
  resendChild = sandbox.child.x |> std.test.eq 11;
  overlayResend = overlaid.overlaidChild.x |> std.test.eq 22;
  templateMethodAccepts = sandbox.child.y |> std.test.eq 7;
  templateMethodRejects = std.test.throws sandbox.badValue.y;
  unguardedParentOverride = sandbox.child.openSlot |> std.test.eq "anything-goes-in-self";
  objectOverridesLeafParent =
    (std.isObject sandbox.child.leafToObject && sandbox.child.leafToObject.b == 15) |> std.test.ok;
  resendUnwrapsChildOutOfChildren =
    let
      mirror = std.mirrorOf sandbox.unwrappedChild;
    in
    (sandbox.unwrappedChild.sub == 5 && !(mirror.slots.children |> std.Attrs.containsKey "sub"))
    |> std.test.ok;
  atomicTaggedReplacement = sandbox.child.maybePort |> std.test.eq std.Option.None;
  ambiguousSiblingThrows = std.test.throws sandbox.ambiguousSibling.a;
  dictNotLattice = !(std.Value.isLattice std.Integer.Sum) |> std.test.ok;
  incompleteReducibleFails =
    !(sandbox.incompleteReducible |> std.Value.implements std.Reducible) |> std.test.ok;
  incompleteChainableFails =
    !(sandbox.incompleteChainable |> std.Value.implements std.Chainable) |> std.test.ok;
  implicitAtomFrozen =
    (
      !std.isObject std.atom.implicit
      && (std.atom.implicit |> std.Attrs.containsKey "evaluated")
      && (std.atom.implicit |> std.Attrs.containsKey "tag")
      && (std.atom.implicit |> std.Attrs.containsKey "derivation")
    )
    |> std.test.ok;
  metadataTree =
    let
      mirror = std.mirrorOf sandbox.metadataDoc;
    in
    (
      std.documentOf sandbox.metadataDoc == std.Option.Some "Custom doc"
      && mirror.metadata.org.example.tag == "v1"
      && mirror.slots.metadata.slot.org.markdown.documentation == "Slot A"
      && !(mirror.slots.metadata |> std.Attrs.containsKey "pruned")
      # Child object metadata lives only on `child.__mirror__`, not duplicated in `slots.metadata`:
      && !(mirror.slots.metadata |> std.Attrs.containsKey "nested")
      && std.documentOf sandbox.metadataDoc.nested == std.Option.Some "Nested doc"
    )
    |> std.test.ok;
  mirrorIsLocal =
    let
      mirror = std.mirrorOf sandbox.metadataDoc;
    in
    (
      (mirror |> std.Attrs.keys) == [
        "metadata"
        "slots"
      ]
    )
    |> std.test.ok;
  mirrorIsSealedAndDeepSeqSafe =
    let
      isolated = std.evaluate {
        boom = throw "must not force sibling";
        child = {
          value = 42;
        };
      };
    in
    (
      builtins.isFunction isolated.child.__mirror__
      && !(builtins.tryEval (isolated.child.__mirror__ { })).success
      && !(builtins.tryEval (isolated.child.__mirror__ { __mirrorKey__ = _: null; })).success
      && !(builtins.tryEval (std.mirrorOf 42)).success
      && builtins.deepSeq isolated.child isolated.child.value == 42
    )
    |> std.test.ok;
  overlayReRootsScope =
    let
      base = std.evaluate (
        std.object (root: {
          num = 1;
          read = {
            value = root.num;
          };
        })
      );
      layer1 = std.evaluate {
        base- = base;
        num = 10;
      };
      layer2 = std.evaluate {
        base- = layer1;
        num = std.resend (prev: prev + 89);
      };
    in
    (base.read.value == 1 && layer1.read.value == 10 && layer2.read.value == 99) |> std.test.ok;
  atomAndObjectIdempotent =
    let
      local = std.evaluate {
        atomValue = std.atom (std.atom 42);
        lazyAtom = std.atom (throw "lazy");
        obj = std.object (
          std.object (_: {
            value = 7;
          })
        );
      };
    in
    (local.atomValue == 42 && local.obj.value == 7 && (local |> std.Attrs.containsKey "lazyAtom"))
    |> std.test.ok;
}
<| { }
