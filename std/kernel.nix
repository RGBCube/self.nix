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
                  { std, ... }:
                  {
                    x = 1;
                    y = std.Int |> std.merge (std.order.early 0);
                    required = std.String;
                    maybePort = std.Option.Some 8080;
                  }
                );
                test.child = std.object (
                  { test, std, ... }:
                  std.merge.concat [
                    { base- = std.order.early test.base; }
                    { x = std.resend (prev: prev + 10); }
                    (std.when true { x = std.order.late 42; })
                    { y = 7; }
                    { maybePort = std.Option.None; }
                  ]
                );
                test.betweenChain = std.merge.concat [
                  ("start" |> std.order.label "base")
                  (std.resend (prev: "${prev}->a") |> std.order.after "base" |> std.order.label "a")
                  (std.resend (prev: "${prev}->b") |> std.order.after "a" |> std.order.label "b")
                  (std.resend (prev: "${prev}->mid") |> std.order.between "a" "b" |> std.order.label "mid")
                  (std.resend (prev: "${prev}->mid2") |> std.order.between "a" "mid" |> std.order.label "mid2")
                ];
                test.cycle = std.merge.concat [
                  ("a" |> std.order.label "a" |> std.order.after "b")
                  ("b" |> std.order.label "b" |> std.order.after "a")
                ];
                test.badValue = std.object (
                  { test, ... }:
                  {
                    base- = test.base;
                    y = "not-an-int";
                  }
                );
                test.cueRange = std.merge.concat [
                  std.Int
                  (std.Value.Bound.gte 1)
                  (std.Value.Bound.lte 65535)
                  8080
                ];
                test.cueRangeBad = std.merge.concat [
                  std.Int
                  (std.Value.Bound.gte 1)
                  (std.Value.Bound.lte 65535)
                  70000
                ];
                test.cueStructOk =
                  std.Value.OpenStruct { port = std.Int; }
                  |> std.merge {
                    port = 443;
                    host = "example.com";
                  };
                test.cueStructBad =
                  std.Value.OpenStruct { port = std.Int; }
                  |> std.merge {
                    port = "bad";
                    host = "example.com";
                  };
                test.cueTwoBounds = (std.Value.Bound.gte 0) |> std.merge (std.Value.Bound.lte 100);
                test.cueIncompatible = std.Int |> std.merge std.String;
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
      in
      std.test.suite {
        throwIfFalse = (42 |> self.throwIf false "boom") |> std.test.eq 42;
        throwIfTrue = std.test.throws (42 |> self.throwIf true "boom");
        resendAndLate = sandbox.test.child.x |> std.test.eq 42;
        constraintAccepts = sandbox.test.child.y |> std.test.eq 7;
        atomicTaggedReplacement = sandbox.test.child.maybePort |> std.test.eq std.Option.None;
        betweenChain = sandbox.test.betweenChain |> std.test.eq "start->a->mid2->mid->b";
        cycleThrows = std.test.throws sandbox.test.cycle;
        badValueThrows = std.test.throws sandbox.test.badValue.y;
        cueRangeOk = sandbox.test.cueRange |> std.test.eq 8080;
        cueRangeBadThrows = std.test.throws sandbox.test.cueRangeBad;
        cueStructOk =
          (sandbox.test.cueStructOk.port == 443 && sandbox.test.cueStructOk.host == "example.com")
          |> std.test.ok;
        cueStructBadThrows = std.test.throws sandbox.test.cueStructBad;
        cueTwoBoundsMeets =
          (50 |> std.Value.lte sandbox.test.cueTwoBounds) && !(150 |> std.Value.lte sandbox.test.cueTwoBounds)
          |> std.test.ok;
        cueIncompatibleThrows = std.test.throws sandbox.test.cueIncompatible;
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
