{ std, ... }:
{
  std.kernel =
    std.doc ''
      Self evaluator internals (`tag`, `slot`, `def`, `runtime`, `throwIf`, and value predicates).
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
                  ]
                );
                test.forkedChild =
                  (
                    std.object (
                      { test, ... }:
                      {
                        base- = test.base;
                        x = std.resend (prev: prev + 10);
                      }
                    )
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
                test.incompleteMonoid = std.object (
                  { std, ... }:
                  {
                    monoid- = std.Monoid;
                    append = y: x: x + y;
                  }
                );
                test.incompleteMonad = std.object (
                  { std, ... }:
                  {
                    monad- = std.Monad;
                    pure = x: [ x ];
                  }
                );
                test.metaDoc =
                  std.doc "Custom doc"
                  <| std.meta { org.example.tag = "v1"; }
                  <| {
                    a = std.doc "Slot A" 1;
                    pruned = std.doc "Gone" <| std.when false 2;
                  };
              }
            )
          );
        forkedOverlay = sandbox |> std.fork {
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
        atomicTaggedReplacement = sandbox.test.child.maybePort |> std.test.eq std.Option.None;
        ambiguousSiblingThrows = std.test.throws sandbox.test.ambiguousSibling.a;
        dictNotLattice = !(std.Value.isLattice std.Int.Sum) |> std.test.ok;
        incompleteMonoidFails = !(sandbox.test.incompleteMonoid |> std.Value.implements std.Monoid) |> std.test.ok;
        incompleteMonadFails = !(sandbox.test.incompleteMonad |> std.Value.implements std.Monad) |> std.test.ok;
        metaTree =
          let
            m = std.reflect sandbox.test.metaDoc;
          in
          (
            std.docOf sandbox.test.metaDoc == std.Option.Some "Custom doc"
            && m.meta.org.example.tag == "v1"
            && m.slots.meta.a.org.markdown.documentation == "Slot A"
            && !(m.slots.meta |> std.Attrs.containsKey "pruned")
          )
          |> std.test.ok;
        forkReRootsLobby =
          let
            forked = std.lobby |> std.fork { test.v = 99; };
          in
          (forked.std.lobby.test.v == 99 && !(std.lobby |> std.Attrs.containsKey "test")) |> std.test.ok;
      }
      <| { }
    );
}
