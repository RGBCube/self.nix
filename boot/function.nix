{ std, ... }:
{
  std.Function = std.object (
    { self, ... }:
    {
      id = x: x;
      const = x: _: x;
      callable = fn: { __functor = self.const fn; };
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
    }
  );
}
