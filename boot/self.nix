{ std, ... }:
let
  toList = x: if builtins.isList x then x else [ x ];
in
{
  std.object =
    std.doc "Marks a lambda (`{ std, self, ... }: ...`) as a Self object definition."
    <| std.kernel.tag.instance std.kernel.tag.types.object;

  std.resend =
    std.doc "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition."
    <| std.kernel.tag.instance std.kernel.tag.types.resend;

  std.merge = {
    __functor = self: self.append;
    empty = std.boundary (std.kernel.tag.mark { });
    append = snd: fst: std.kernel.tag.instance std.kernel.tag.types.merge { inherit fst snd; };
    fold = std.List.fold std.merge.empty (acc: x: acc |> std.merge.append x);
  };

  std.boundary = {
    __functor = _: std.kernel.tag.instance std.kernel.tag.types.boundary;
    implicit = { };
  };

  std.meta =
    metaDef: value:
    let
      prev = value |> std.kernel.tag.get std.kernel.tag.types.meta;
      combined = prev |> std.Option.mapOr metaDef (p: p |> std.merge.append metaDef);
    in
    (if std.kernel.tag.isTagged value then value else std.merge.empty |> std.merge.append value)
    // (combined |> std.kernel.tag.instance std.kernel.tag.types.meta);

  std.doc =
    text:
    std.meta {
      org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    };

  std.order = {
    __functor =
      _: spec: value:
      let
        prev =
          value
          |> std.kernel.tag.get std.kernel.tag.types.order
          |> std.Option.unwrapOr std.kernel.def.emptyOrder;
      in
      (if std.kernel.tag.isTagged value then value else std.merge.empty |> std.merge.append value)
      // (std.kernel.def.mergeOrder prev spec |> std.kernel.tag.instance std.kernel.tag.types.order);

    normal = "normal";
    label = name: std.order { labels = [ name ]; };
    before = target: std.order { before = toList target; };
    after = target: std.order { after = toList target; };
    between =
      lo: hi:
      std.order {
        after = toList lo;
        before = toList hi;
      };
    early = std.order { before = [ "normal" ]; };
    late = std.order { after = [ "normal" ]; };
    finalize = std.order {
      labels = [ "finalize" ];
      after = [ "normal" ];
    };
  };

  std.reflect =
    std.doc
      "Returns the Self mirror (`{ baseStd; defs; parent; path; root; meta; slots; }`) of an object."
      (
        value:
        value.__mirror__
        |> std.trivial.throwIf (!std.kernel.isEvaluated value) "reflect: expected an object"
      );

  std.pathOf = std.doc "Renders an object's dotted lobby path (e.g. `.example.Color`)." (
    obj: (std.reflect obj).path |> std.kernel.renderPath
  );

  std.fork =
    std.doc ''
      Copy-on-Write forks a Self object (or a root lobby) with `delta` layered at higher precedence.
      Forking a root lobby re-roots `root` inside the fork so transitive lookups see the overlaid definitions.
    ''
    <| (
      delta: target:
      let
        m = std.reflect target;
      in
      std.kernel.runtime.evalObject {
        inherit (m)
          baseStd
          parent
          path
          root
          ;
        defs =
          (m.defs |> std.List.map (entry: entry // { depth = entry.depth + 1; }))
          ++ (delta |> std.kernel.def.flatten { });
      }
    );

  std.when = std.doc "Conditional definition (`std.merge.empty` when false, the monoid identity)." (
    condition: content: if condition then content else std.merge.empty
  );
}
