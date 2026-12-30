{ std, ... }:
{
  std.Option = std.object (
    { self, std, ... }:
    {
      None = {
        __tag__ = "std.Option.None";
      };

      Some = value: {
        __tag__ = "std.Option.Some";
        __value__ = value;
      };

      match =
        let
          isTag = tag: opt: (opt ? __tag__) && opt.__tag__ == tag;
        in
        { Some, None }:
        opt:
        if isTag "std.Option.Some" opt then
          Some opt.__value__
        else if isTag "std.Option.None" opt then
          None opt
        else
          throw "Option.match: expected std.Option.Some or std.Option.None";

      unwrap' = self.match {
        Some = std.Function.id;
        None = std.Function.const (throw "Option.unwrap': called on None");
      };

      expect' =
        msg:
        self.match {
          Some = std.Function.id;
          None = std.Function.const (throw msg);
        };

      unwrapOr =
        default:
        self.match {
          Some = std.Function.id;
          None = std.Function.const default;
        };

      map =
        f:
        self.match {
          Some = value: self.Some (f value);
          None = std.Function.const self.None;
        };

      mapOr =
        default: f:
        self.match {
          Some = f;
          None = std.Function.const default;
        };

      flatMap =
        f:
        self.match {
          Some = f;
          None = std.Function.const self.None;
        };

      filter =
        pred:
        self.match {
          Some = value: pred value |> std.Bool.thenSome value;
          None = std.Function.const self.None;
        };

      toList = self.match {
        Some = std.List.pure;
        None = std.Function.const std.List.empty;
      };
    }
  );

  std.atom.implicit.tag = std.Attrs.containsKey "__tag__";
}
