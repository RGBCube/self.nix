{ self, std, ... }:
let
  sandbox = std.evaluate {
    inherit std;
    base = std.object (
      { self, ... }:
      {
        x = 1;
        rawY = 0;
        y = self.rawY |> std.Value.check' std.Integer;
        openSlot = std.Integer;
        maybePort = std.Option.Some 8080;
        leafToObject = 42;
      }
    );
    child = std.object (
      { base, ... }:
      std.merge.concat [
        { base- = base; }
        { x = std.resend (prev: prev + 10); }
        { rawY = 7; }
        # Pure Self: parent slot (even a lattice schema!) can be freely overridden incompatibly:
        { openSlot = "anything-goes-in-self"; }
        { maybePort = std.Option.None; }
        # Object overriding a leaf parent slot must evaluate as a real Self object:
        {
          leafToObject = std.object (
            { self, ... }:
            {
              a = 10;
              b = self.a + 5;
            }
          );
        }
      ]
    );
    forkedChild = std.object (
      { base, ... }:
      {
        base- = base;
        x = std.resend (prev: prev + 10);
      }
    );
    baseSub = {
      sub = {
        a = 5;
      };
    };
    unwrappedChild = std.object (
      { baseSub, ... }:
      {
        base- = baseSub;
        sub = std.resend (prev: prev.a);
      }
    );
    badValue = std.object (
      { base, ... }:
      {
        base- = base;
        rawY = "not-an-int";
      }
    );
    ambiguousSibling = std.merge.concat [
      { a = 1; }
      { a = 2; }
    ];
    incompleteReducible = std.object (
      { ... }:
      {
        reducible- = std.Reducible;
        combine = y: x: x + y;
      }
    );
    incompleteChainable = std.object (
      { ... }:
      {
        chainable- = std.Chainable;
        pure = x: [ x ];
      }
    );
    metaDoc =
      std.document "Custom doc"
      <| std.metadata { org.example.tag = "v1"; }
      <| {
        a = std.document "Slot A" 1;
        pruned = std.document "Gone" <| std.when false 2;
        nested = std.document "Nested doc" <| { v = 1; };
      };
  };
  forkedOverlay =
    sandbox
    |> std.fork {
      forkedChild.x = std.resend (prev: prev * 2);
    };
in
std.document ''
  Self 3.0 evaluator internals (`expression`, `slot`, `definition`, `runtime`, `throwIf`, `isAtom`).
''
<| std.test.suite {
  throwIfFalse = (42 |> self.throwIf false "boom") |> std.test.eq 42;
  throwIfTrue = std.test.throws (42 |> self.throwIf true "boom");
  resendChild = sandbox.child.x |> std.test.eq 11;
  forkOverlayResend = forkedOverlay.forkedChild.x |> std.test.eq 22;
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
  metaTree =
    let
      mirror = std.mirrorOf sandbox.metaDoc;
    in
    (
      std.documentOf sandbox.metaDoc == std.Option.Some "Custom doc"
      && mirror.metadata.org.example.tag == "v1"
      && mirror.slots.metadata.a.org.markdown.documentation == "Slot A"
      && !(mirror.slots.metadata |> std.Attrs.containsKey "pruned")
      # Child object metadata lives only on `child.__mirror__.meta`, not duplicated in `slots.meta`:
      && !(mirror.slots.metadata |> std.Attrs.containsKey "nested")
      && std.documentOf sandbox.metaDoc.nested == std.Option.Some "Nested doc"
    )
    |> std.test.ok;
  mirrorIsLocal =
    let
      mirror = std.mirrorOf sandbox.metaDoc;
    in
    (
      (mirror |> std.Attrs.keys) == [
        "metadata"
        "slots"
      ]
    )
    |> std.test.ok;
  forkReRootsScope =
    let
      base = std.evaluate {
        v = 1;
        read = std.object ({ v, ... }: { value = v; });
      };
      forked = base |> std.fork { v = 99; };
    in
    (forked.read.value == 99 && base.read.value == 1) |> std.test.ok;
  atomAndObjectIdempotent =
    let
      local = std.evaluate {
        a = std.atom (std.atom 42);
        lazyAtom = std.atom (throw "lazy");
        o = std.object (std.object ({ ... }: { v = 7; }));
      };
    in
    (local.a == 42 && local.o.v == 7 && (local |> std.Attrs.containsKey "lazyAtom")) |> std.test.ok;
}
<| { }
