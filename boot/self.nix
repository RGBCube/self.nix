{ std, ... }:
let
  rawMeta = meta: value: std.kernel.expr "meta" { inherit meta value; };
  rawDoc =
    text:
    rawMeta {
      org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    };
in
{
  std.object =
    rawDoc "Marks a lambda (`{ std, self, ... }: ...`) as a Self object definition."
    <| (
      fn:
      if (fn ? __self__) && fn.__self__ == "object" then
        fn
      else
        std.kernel.expr "object" { inherit fn; }
    );

  std.resend =
    rawDoc "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition."
    <| (fn: std.kernel.expr "resend" { inherit fn; });

  std.merge = {
    __functor = self: self.combine;
    empty = std.atom (std.kernel.expr "empty" { });
    combine = snd: fst: std.kernel.expr "merge" { inherit fst snd; };
    concat = std.List.fold std.merge.empty (acc: x: acc |> std.merge.combine x);
  };

  std.atom = {
    __functor = _: value: std.kernel.expr "atom" { inherit value; };
    implicit = { };
  };

  std.meta = rawDoc "Attaches a Self metadata definition (evaluated into the object/slot mirror's `.meta` Self tree) to any value or Self object." rawMeta;

  std.doc = rawDoc "Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object." rawDoc;

  std.isObject =
    rawDoc "Returns whether `value` is an evaluated Self object (carries `__mirror__`)."
    <| std.Attrs.containsKey "__mirror__";

  std.reflect =
    rawDoc
      "Returns the Self mirror (`{ baseStd; defs; origin; parent; path; root; meta; slots; }`) of an object."
      (value: value.__mirror__ |> std.kernel.throwIf (!std.isObject value) "reflect: expected an object");

  std.keysOf =
    rawDoc
      "Returns the regular slot names of a Self object, or the attribute keys of a plain Nix attrset."
      (value: if std.isObject value then (std.reflect value).slots.all else value |> std.Attrs.keys);

  std.pathOf = rawDoc "Renders an object's dotted lobby path (e.g. `.example.Color`)." (
    obj: (std.reflect obj).path |> std.kernel.renderPath
  );

  std.fork =
    rawDoc ''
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
        origin = if std.List.isEmpty m.path then std.Option.Some m.path else std.Option.None;
        defs =
          (m.defs |> std.List.map (entry: entry // { forkDepth = entry.forkDepth + 1; }))
          ++ (delta |> std.kernel.def.flatten { });
      }
    );

  std.when = rawDoc "Conditional definition (`std.merge.empty` when false, the monoid identity)." (
    condition: content: if condition then content else std.merge.empty
  );
}
