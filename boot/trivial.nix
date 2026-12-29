{ std, ... }:
{
  std.trivial =
    std.doc ''
      Core combinators (`id`, `const`, `callable`, `undefined`, `throwIf`, `fix`, `flip`, `compose`).
    ''
    <| {
      id = x: x;
      const = x: _: x;
      callable = fn: { __functor = std.trivial.const fn; };
      undefined = std.boundary (throw "std.trivial.undefined: accessed uninitialized/unit value");
      throwIf =
        cond: msg: value:
        if cond then throw msg else value;
      fix =
        f:
        let
          x = f x;
        in
        x;
      flip =
        f: b: a:
        f a b;
      compose =
        f: g: x:
        f (g x);
    };
}
