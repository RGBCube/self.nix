{ std, ... }:
{
  std.kernel =
    std.doc ''
      Self 3.0 evaluator internals (`expr`, `slot`, `def`, `runtime`, `throwIf`, `isAtom`).
    ''
    <| std.object (
      { self, std, ... }:
      let
        sandbox =
          std.lobby
          |> std.fork (
            std.object (
              { std, ... }:
              {
                test.base = std.object (
                  { self, std, ... }:
                  {
                    x = 1;
                    rawY = 0;
                    y = self.rawY |> std.Value.check' std.Int;
                    openSlot = std.Int;
                    maybePort = std.Option.Some 8080;
                    leafToObj = 42;
                  }
                );
                test.child = std.object (
                  { test, std, ... }:
                  std.merge.concat [
                    { base- = test.base; }
                    { x = std.resend (prev: prev + 10); }
                    { rawY = 7; }
                    # Pure Self: parent slot (even a lattice schema!) can be freely overridden incompatibly:
                    { openSlot = "anything-goes-in-self"; }
                    { maybePort = std.Option.None; }
                    # Object overriding a leaf parent slot must evaluate as a real Self object:
                    {
                      leafToObj = std.object (
                        { self, ... }:
                        {
                          a = 10;
                          b = self.a + 5;
                        }
                      );
                    }
                  ]
                );
                test.forkedChild = std.object (
                  { test, ... }:
                  {
                    base- = test.base;
                    x = std.resend (prev: prev + 10);
                  }
                );
                test.baseSub = {
                  sub = {
                    a = 5;
                  };
                };
                test.unwrappedChild = std.object (
                  { test, ... }:
                  {
                    base- = test.baseSub;
                    sub = std.resend (prev: prev.a);
                  }
                );
                test.badValue = std.object (
                  { test, ... }:
                  {
                    base- = test.base;
                    rawY = "not-an-int";
                  }
                );
                test.ambiguousSibling = std.merge.concat [
                  { a = 1; }
                  { a = 2; }
                ];
                test.incompleteReducible = std.object (
                  { std, ... }:
                  {
                    reducible- = std.Reducible;
                    combine = y: x: x + y;
                  }
                );
                test.incompleteChainable = std.object (
                  { std, ... }:
                  {
                    chainable- = std.Chainable;
                    pure = x: [ x ];
                  }
                );
                test.metaDoc =
                  std.doc "Custom doc"
                  <| std.meta { org.example.tag = "v1"; }
                  <| {
                    a = std.doc "Slot A" 1;
                    pruned = std.doc "Gone" <| std.when false 2;
                    nested = std.doc "Nested doc" <| { v = 1; };
                  };
              }
            )
          );
        forkedOverlay =
          sandbox
          |> std.fork {
            test.forkedChild.x = std.resend (prev: prev * 2);
          };
      in
      std.test.suite {
        throwIfFalse = (42 |> self.throwIf false "boom") |> std.test.eq 42;
        throwIfTrue = std.test.throws (42 |> self.throwIf true "boom");
        resendChild = sandbox.test.child.x |> std.test.eq 11;
        forkOverlayResend = forkedOverlay.test.forkedChild.x |> std.test.eq 22;
        templateMethodAccepts = sandbox.test.child.y |> std.test.eq 7;
        templateMethodRejects = std.test.throws sandbox.test.badValue.y;
        unguardedParentOverride = sandbox.test.child.openSlot |> std.test.eq "anything-goes-in-self";
        objectOverridesLeafParent =
          (std.isObject sandbox.test.child.leafToObj && sandbox.test.child.leafToObj.b == 15) |> std.test.ok;
        resendUnwrapsChildOutOfChildren =
          let
            m = std.reflect sandbox.test.unwrappedChild;
          in
          (sandbox.test.unwrappedChild.sub == 5 && !(m.slots.children |> std.Attrs.containsKey "sub"))
          |> std.test.ok;
        atomicTaggedReplacement = sandbox.test.child.maybePort |> std.test.eq std.Option.None;
        ambiguousSiblingThrows = std.test.throws sandbox.test.ambiguousSibling.a;
        dictNotLattice = !(std.Value.isLattice std.Int.Sum) |> std.test.ok;
        incompleteReducibleFails =
          !(sandbox.test.incompleteReducible |> std.Value.implements std.Reducible) |> std.test.ok;
        incompleteChainableFails =
          !(sandbox.test.incompleteChainable |> std.Value.implements std.Chainable) |> std.test.ok;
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
            m = std.reflect sandbox.test.metaDoc;
          in
          (
            std.docOf sandbox.test.metaDoc == std.Option.Some "Custom doc"
            && m.meta.org.example.tag == "v1"
            && m.slots.meta.a.org.markdown.documentation == "Slot A"
            && !(m.slots.meta |> std.Attrs.containsKey "pruned")
            # Child object metadata lives only on `child.__mirror__.meta`, not duplicated in `slots.meta`:
            && !(m.slots.meta |> std.Attrs.containsKey "nested")
            && std.docOf sandbox.test.metaDoc.nested == std.Option.Some "Nested doc"
          )
          |> std.test.ok;
        forkReRootsLobby =
          let
            forked = std.lobby |> std.fork { test.v = 99; };
          in
          (forked.std.lobby.test.v == 99 && !(std.lobby |> std.Attrs.containsKey "test")) |> std.test.ok;
        atomAndObjectIdempotent =
          let
            forked =
              std.lobby
              |> std.fork {
                a = std.atom (std.atom 42);
                lazyAtom = std.atom (throw "lazy");
                o = std.object (std.object ({ ... }: { v = 7; }));
              };
          in
          (forked.a == 42 && forked.o.v == 7 && (forked |> std.Attrs.containsKey "lazyAtom")) |> std.test.ok;
      }
      <| { }
    );
}
