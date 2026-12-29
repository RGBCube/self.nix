{ std, ... }:
{
  std.Function = {
    value- = std.Value.Basic "std.Function";
    id = x: x;
    const = x: _: x;
    callable = fn: { __functor = std.Function.const fn; };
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
