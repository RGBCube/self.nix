{ std, ... }:
{
  # Note: inside pre-Self bootstrap, `Option` / `Result` / `Dag.Error` spread
  # `Type.Variant { ... } // { ... }` directly; user Self objects delegate via `variant-`.
  std.Option =
    std.doc ''
      Optional value (`std.Option.Some` or `std.Option.None`), callable as `std.Option T`.
    ''
    <| (
      std.trivial.functor (
        type:
        std.Type.Variant {
          Some = std.Option.Some type;
          inherit (std.Option) None;
        }
      )
      // std.Type.Variant {
        inherit (std.Option) Some None;
      }
      // {
        Some = std.Type.Data "std.Option.Some" std.Any;
        None = std.Type.Unit "std.Option.None";

        fromNullable = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

        any =
          pred:
          std.Option.match {
            Some = pred;
            None = std.trivial.const false;
          };

        all =
          pred:
          std.Option.match {
            Some = pred;
            None = std.trivial.const true;
          };

        collect = std.List.fold (std.Option.Some std.List.empty) (
          acc: opt: acc |> std.Option.flatMap (xs: opt |> std.Option.map (x: xs ++ [ x ]))
        );

        unwrap' = std.Option.match {
          Some = std.trivial.id;
          None = std.trivial.const (throw "Option.unwrap': called on None");
        };

        expect' =
          msg:
          std.Option.match {
            Some = std.trivial.id;
            None = std.trivial.const (throw msg);
          };

        unwrapOr =
          default:
          std.Option.match {
            Some = std.trivial.id;
            None = std.trivial.const default;
          };

        map =
          f:
          std.Option.match {
            Some = value: std.Option.Some (f value);
            None = std.trivial.const std.Option.None;
          };

        mapOr =
          default: f:
          std.Option.match {
            Some = f;
            None = std.trivial.const default;
          };

        flatMap =
          f:
          std.Option.match {
            Some = f;
            None = std.trivial.const std.Option.None;
          };

        filter =
          pred:
          std.Option.match {
            Some = value: pred value |> std.Bool.thenSome value;
            None = std.trivial.const std.Option.None;
          };

        flatten = std.Option.flatMap (std.Type.check' std.Option);

        and =
          other:
          std.Option.match {
            Some = std.trivial.const other;
            None = std.trivial.const std.Option.None;
          };

        or =
          other: opt:
          opt
          |> std.Option.match {
            Some = std.trivial.const opt;
            None = std.trivial.const other;
          };

        xor =
          other: opt:
          opt
          |> std.Option.match {
            Some = std.trivial.const (
              if other |> std.Type.memberOf std.Option.Some then std.Option.None else opt
            );
            None = std.trivial.const other;
          };

        zip =
          other:
          std.Option.match {
            Some =
              fst:
              other
              |> std.Option.map (snd: {
                inherit fst snd;
              });
            None = std.trivial.const std.Option.None;
          };

        zipWith =
          f: other:
          std.Option.match {
            Some = a: other |> std.Option.map (b: f a b);
            None = std.trivial.const std.Option.None;
          };

        toList = std.Option.match {
          Some = std.List.once;
          None = std.trivial.const std.List.empty;
        };

        toNullable = std.Option.match {
          Some = std.trivial.id;
          None = std.trivial.const null;
        };

        okOr =
          err:
          std.Option.match {
            Some = std.Result.Ok;
            None = std.trivial.const (std.Result.Err err);
          };
      }
    );
}
