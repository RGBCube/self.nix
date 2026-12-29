{ std, ... }:
let
  mkOption =
    type:
    std.Function.fix (
      Option:
      std.Value.Variant { inherit (Option) Some None; }
      // {
        None = std.Value.Unit "std.Option.None";
        Some = std.Value.Data "std.Option.Some" type;

        fromNullable = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

        any =
          pred:
          Option.match {
            Some = pred;
            None = std.Function.const false;
          };

        all =
          pred:
          Option.match {
            Some = pred;
            None = std.Function.const true;
          };

        unwrap' = Option.match {
          Some = std.Function.id;
          None = std.Function.const (throw "Option.unwrap': called on None");
        };

        expect' =
          msg:
          Option.match {
            Some = std.Function.id;
            None = std.Function.const (throw msg);
          };

        unwrapOr =
          default:
          Option.match {
            Some = std.Function.id;
            None = std.Function.const default;
          };

        map =
          f:
          Option.match {
            Some = value: Option.Some (f value);
            None = std.Function.const Option.None;
          };

        mapOr =
          default: f:
          Option.match {
            Some = f;
            None = std.Function.const default;
          };

        flatMap =
          f:
          Option.match {
            Some = f;
            None = std.Function.const Option.None;
          };

        filter =
          pred:
          Option.match {
            Some = value: pred value |> std.Bool.thenSome value;
            None = std.Function.const Option.None;
          };

        flatten = Option.flatMap (std.Value.check' std.Option);

        alt =
          other: opt:
          opt
          |> Option.match {
            Some = std.Function.const opt;
            None = std.Function.const other;
          };

        toList = Option.match {
          Some = std.List.pure;
          None = std.Function.const std.List.empty;
        };
      }
    );
in
{
  std.Option = std.Value.Parameterized (O: O std.Any) mkOption;
}
