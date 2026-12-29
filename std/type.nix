{ std, ... }:
let
  # Private bootstrap helper: avoids `Type` <-> `Option` recursion when checking dunder/ADT fields.
  hasAnd =
    name: pred: attrs:
    (attrs |> std.Attrs.containsKey name) && pred attrs.${name};
  mk =
    {
      __description__,
      __is__,
      __unwrap__ ? std.trivial.id,
    }:
    {
      inherit __description__ __is__;
      __unwrap__ =
        value: __unwrap__ value |> std.trivial.throwIf (!__is__ value) "expected ${__description__}";
    };
  Type' =
    name: is:
    mk {
      __description__ = name;
      __is__ = is;
    };
in
{
  std.Type =
    std.doc ''
      Unified value/type subtyping lattice (values ARE types).

      Every type implements `{ __description__; __is__; __unwrap__; }` (inherited via Self parents, tracked in `slots.meta`), accessed uniformly via `Type.{memberOf,contains,check,check',unwrap,unwrap',describe}`.
      `Type.from` lifts any Nix value into a type:
      - Type object -> pass-through
      - ADT value (`{ __type__; __value__?; }`) -> nominal tagged type (recursing into `__value__`)
      - Attrs / Self object -> exact-schema struct
      - List -> exact-length tuple
      - Primitive (`3`, `"foo"`, `true`, `null`) -> singleton literal type

      Constructors: `Type name is`, `Type.Unit`, `Type.Data`, `Type.Struct`, `Type.Tuple`, `Type.Variant`.
    ''
    <| (
      std.trivial.functor Type'
      // Type' "std.Type" (
        value:
        builtins.isAttrs value
        && (value |> hasAnd "__description__" builtins.isString)
        && (value |> hasAnd "__is__" builtins.isFunction)
        && (value |> hasAnd "__unwrap__" builtins.isFunction)
      )
      // {
        Unit = name: { __type__ = name; };

        Data =
          name: type:
          let
            type' = std.Type.from type;
          in
          std.trivial.functor (value: {
            __type__ = name;
            __value__ = value;
          })
          // mk {
            __description__ = "${name}<${std.Type.describe type'}>";
            __is__ =
              value:
              (value |> hasAnd "__type__" (std.cmp.eq name))
              && (value |> hasAnd "__value__" (std.Type.memberOf type'));
            __unwrap__ = value: value.__value__;
          };

        Struct =
          types:
          let
            types' = types |> std.Attrs.map (std.trivial.const std.Type.from);
          in
          std.Type
            "{ ${
              types'
              |> std.Attrs.entries
              |> std.List.map ({ name, value }: "${name}: ${std.Type.describe value}")
              |> std.String.join "; "
            } }"
            (
              value:
              (value |> std.Type.memberOf std.Attrs)
              && (
                types'
                |> std.Attrs.keys
                |> std.List.all (name: value |> hasAnd name (std.Type.memberOf types'.${name}))
              )
              && (std.kernel.keysOf value |> std.List.all (name: types' |> std.Attrs.containsKey name))
            );

        Tuple =
          types:
          let
            types' = types |> std.List.map std.Type.from;
          in
          std.Type "[ ${types' |> std.List.map std.Type.describe |> std.String.join ", "} ]" (
            value:
            builtins.isList value
            && std.List.length value == std.List.length types'
            && (types' |> std.List.zip value |> std.List.all ({ fst, snd }: snd |> std.Type.memberOf fst))
          );

        Variant =
          types:
          let
            types' = types |> std.Attrs.map (std.trivial.const std.Type.from);
            names = types' |> std.Attrs.keys;
            description =
              types'
              |> std.Attrs.values
              |> std.List.map std.Type.describe
              |> std.String.join " | ";
            dispatch =
              fallback: handlers: value:
              let
                unknown =
                  handlers |> std.Attrs.keys |> std.List.filter (name: !(types' |> std.Attrs.containsKey name));
                matched = names |> std.List.filter (name: value |> std.Type.memberOf types'.${name});
                name = builtins.elemAt matched 0;
              in
              if !std.List.isEmpty unknown then
                throw "Type.Variant.match: unknown variant handlers [${unknown |> std.String.join ", "}]"
              else if std.List.isEmpty matched then
                throw "Type.Variant.match: expected ${description}, got ${
                  toString (value |> std.Attrs.get "__type__" |> std.Option.unwrapOr "value")
                }"
              else if std.List.length matched > 1 then
                throw "Type.Variant.match: ambiguous match across [${matched |> std.String.join ", "}]"
              else if handlers |> std.Attrs.containsKey name then
                handlers.${name} (value |> std.Type.unwrap' types'.${name})
              else
                fallback value;
          in
          std.Type description (value: types' |> std.Attrs.values |> std.List.any (std.Type.contains value))
          // {
            match =
              handlers: value:
              let
                missing = names |> std.List.filter (name: !(handlers |> std.Attrs.containsKey name));
              in
              if !std.List.isEmpty missing then
                throw "Type.Variant.match: non-exhaustive handlers, missing [${missing |> std.String.join ", "}]"
              else
                dispatch (std.trivial.const (throw "unreachable")) handlers value;

            matchOr = dispatch;
          };

        from =
          type:
          if std.Type.__is__ type then
            type
          else if builtins.isAttrs type && (type |> std.Attrs.containsKey "__type__") then
            let
              tag = type.__type__;
              hasValue = type |> std.Attrs.containsKey "__value__";
              inner' = std.Type.from type.__value__;
            in
            mk {
              __description__ = if hasValue then "${tag}<${std.Type.describe inner'}>" else tag;
              __is__ =
                value:
                (value |> hasAnd "__type__" (std.cmp.eq tag))
                && (
                  if hasValue then
                    value |> hasAnd "__value__" (std.Type.memberOf inner')
                  else
                    !(value |> std.Attrs.containsKey "__value__")
                );
              __unwrap__ = value: if hasValue then value.__value__ else std.trivial.undefined;
            }
          else if builtins.isAttrs type then
            std.Type.Struct (
              if std.kernel.isEvaluated type then
                std.kernel.keysOf type |> std.Attrs.fromKeys (name: type.${name})
              else
                type
            )
          else if builtins.isList type then
            std.Type.Tuple type
          else
            std.Type (
              if
                builtins.isInt type
                || builtins.isFloat type
                || builtins.isBool type
                || builtins.isString type
                || builtins.isNull type
              then
                builtins.toJSON type
              else
                "<value>"
            ) (value: value == type);

        memberOf = type: value: (std.Type.from type).__is__ value;
        contains = value: type: value |> std.Type.memberOf type;
        check = type: value: (value |> std.Type.memberOf type) |> std.Bool.thenSome value;
        check' =
          type: value:
          let
            type' = std.Type.from type;
          in
          value |> std.Type.check type' |> std.Option.expect' "expected ${std.Type.describe type'}";
        unwrap =
          type: value:
          let
            type' = std.Type.from type;
          in
          (value |> std.Type.memberOf type') |> std.Bool.thenSome (value |> std.Type.unwrap' type');
        unwrap' = type: value: (std.Type.from type).__unwrap__ value;
        describe = type: (std.Type.from type).__description__;
      }
    );

  std.boundary.implicit.type = std.Attrs.containsKey "__type__";

  std.Any =
    std.doc ''
      Top of the subtyping lattice (`⊤`); contains every Nix value.
    ''
    <| std.Type "std.Any" (std.trivial.const true);
}
