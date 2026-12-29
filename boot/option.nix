{ std, ... }:
let
  mkOption =
    type:
    std.trivial.fix (
      Option:
      std.Type.Variant { inherit (Option) Some None; }
      // {
        None = std.Type.Unit "std.Option.None";
        Some = std.Type.Data "std.Option.Some" type;

        fromNullable = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

        any =
          pred:
          Option.match {
            Some = pred;
            None = std.trivial.const false;
          };

        all =
          pred:
          Option.match {
            Some = pred;
            None = std.trivial.const true;
          };

        unwrap' = Option.match {
          Some = std.trivial.id;
          None = std.trivial.const (throw "Option.unwrap': called on None");
        };

        expect' =
          msg:
          Option.match {
            Some = std.trivial.id;
            None = std.trivial.const (throw msg);
          };

        unwrapOr =
          default:
          Option.match {
            Some = std.trivial.id;
            None = std.trivial.const default;
          };

        map =
          f:
          Option.match {
            Some = value: Option.Some (f value);
            None = std.trivial.const Option.None;
          };

        mapOr =
          default: f:
          Option.match {
            Some = f;
            None = std.trivial.const default;
          };

        flatMap =
          f:
          Option.match {
            Some = f;
            None = std.trivial.const Option.None;
          };

        filter =
          pred:
          Option.match {
            Some = value: pred value |> std.Bool.thenSome value;
            None = std.trivial.const Option.None;
          };

        flatten = Option.flatMap (std.Type.check' std.Option);

        or =
          other: opt:
          opt
          |> Option.match {
            Some = std.trivial.const opt;
            None = std.trivial.const other;
          };

        toList = Option.match {
          Some = std.List.once;
          None = std.trivial.const std.List.empty;
        };
      }
    );
in
{
  std.Option = {
    type- = mkOption std.Any;
    __functor = self: type: self // mkOption type;
  };
}
