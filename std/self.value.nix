{ std, org }:
let
  # Sole owner of internal value-lattice (`__lattice`) and tagged-data (`__tag`, `__value`) representation.
  tag = {
    unit = name: { __tag = name; };
    data = name: value: {
      __tag = name;
      __value = value;
    };
    isData = value: value ? __tag && value ? __value;
    nameOf =
      value: value ? __tag && std.__builtins.isString value.__tag |> std.Bool.thenSome value.__tag;
    payloadOf = value: value.__value;
    decompose = value: {
      name = value.__tag;
      inner = value.__value;
    };
  };

  lattice = {
    make = node: { __lattice = node // tag.unit "std.Value.Lattice"; };
    is =
      value: value ? __lattice && value.__lattice ? kind && std.__builtins.isString value.__lattice.kind;
    nodeOf = value: value.__lattice;
  };

  hasAnd =
    name: pred: attrs:
    attrs ? ${name} && pred attrs.${name};

  isLeafAtom = value: !std.isObject value && std.isAtom value;

  isLattice = lattice.is;

  isCallable = value: std.__builtins.isFunction value || std.callable.is value;

  mkLattice = lattice.make;

  neverNode = mkLattice { kind = "never"; };
  anyNode = mkLattice { kind = "any"; };
  abstractUnit = tag.unit "std.Value.Abstract";

  # Strict value equality preserving Nix `Integer` vs `Float` distinction (`1 != 1.0`).
  sameScalar =
    left: right: std.__builtins.typeOf left == std.__builtins.typeOf right && left == right;

  atomKindOf =
    value:
    std.Attrs.get (std.__builtins.typeOf value) {
      "null" = "org.nixos.nix.Null";
      bool = "std.Bool";
      int = "std.Integer";
      float = "std.Float";
      string = "std.String";
      path = "org.nixos.nix.Path";
      lambda = "std.Function";
    };

  valueKindOf = value: atomKindOf value |> std.Option.unwrapOr (std.__builtins.typeOf value);

  isOrderable =
    value: std.__builtins.isInt value || std.__builtins.isFloat value || std.__builtins.isString value;

  # For Integer, normalize strict bounds: `>n` ≡ `>=(n+1)` and `<n` ≡ `<=(n-1)`.
  normIntegerBound = std.Function.applyIfBy (bound: std.__builtins.isInt bound.value) (
    bound:
    {
      gt = bound // {
        op = "gte";
        value = bound.value + 1;
      };
      lt = bound // {
        op = "lte";
        value = bound.value |> std.Integer.sub 1;
      };
    }
    .${bound.op} or bound
  );

  boundMatches =
    op: right: left:
    {
      match = std.__builtins.isString left && (left |> std.String.match right) != std.Option.None;
      notMatch = std.__builtins.isString left && (left |> std.String.match right) == std.Option.None;
    }
    .${op} or (
      valueKindOf left == valueKindOf right
      && (
        {
          lt = left |> std.cmp.lt right;
          lte = left |> std.cmp.lte right;
          gt = left |> std.cmp.gt right;
          gte = left |> std.cmp.gte right;
          ne = left != right;
        }
        .${op} or false
      )
    );

  isConcrete =
    value:
    [
      {
        when = isLattice value;
        value = false;
      }
      {
        when = tag.isData value;
        value = isConcrete (tag.payloadOf value);
      }
      {
        when = isLeafAtom value;
        value = true;
      }
      {
        when = std.__builtins.isList value;
        value = value |> std.List.all isConcrete;
      }
      {
        when = std.__builtins.isAttrs value;
        value = value |> std.Attrs.keys |> std.List.all (name: isConcrete value.${name});
      }
    ]
    |> std.Bool.cond true;

  nodeOf =
    value:
    [
      {
        when = isLattice value;
        value = lattice.nodeOf value;
      }
      {
        when = tag.isData value;
        value = tag.decompose value // {
          kind = "data";
        };
      }
      {
        when = std.__builtins.isAttrs value && !isLeafAtom value;
        value = {
          kind = "attrs";
          fields = value |> std.Attrs.keys |> std.Attrs.fromKeys (name: value.${name});
          optional = { };
          rest = neverNode;
        };
      }
      {
        when = std.__builtins.isList value;
        value = {
          kind = "list";
          elements = value;
          tail = neverNode;
        };
      }
    ]
    |> std.Bool.cond {
      kind = "scalar";
      inherit value;
    };

  isNeverNode = value: (nodeOf value).kind == "never";
  isAnyNode = value: (nodeOf value).kind == "any";
  isAnyFn = node: node.kind == "function" && isNeverNode node.input && isAnyNode node.output;

  describeScalar =
    value:
    [
      {
        when =
          std.__builtins.isInt value
          || std.__builtins.isFloat value
          || std.__builtins.isBool value
          || std.__builtins.isString value
          || std.__builtins.isNull value;
        value = std.__builtins.toJSON value;
      }
      {
        when = std.__builtins.isPath value;
        value = org.nixos.nix.Path.toString value;
      }
      {
        when = std.__builtins.isFunction value;
        value =
          let
            arguments = std.Function.arguments value;
          in
          std.Attrs.isEmpty arguments
          |> std.Bool.branch "<lambda>" "<lambda { ${
            arguments
            |> std.Attrs.entries
            |> std.List.map ({ name, value }: "${name}${value |> std.Bool.thenString "?"}")
            |> std.String.join ", "
          } }>";
      }
      {
        when = tag.nameOf value != std.Option.None;
        value = tag.nameOf value |> std.Option.unwrap';
      }
      {
        when = std.isObject value;
        value = "<object>";
      }
      {
        when = isLeafAtom value;
        value = "<${value |> std.Attrs.get "type" |> std.Option.unwrapOr "atom"}${
          value |> std.Attrs.get "name" |> std.Option.mapOr "" (name: " ${name}")
        }>";
      }
    ]
    |> std.Bool.cond "<value>";

  describeNode =
    node:
    std.Attrs.get node.kind {
      never = "std.Never";
      any = "std.Any";
      function =
        isNeverNode node.input && isAnyNode node.output
        |> std.Bool.branch "std.Function" "(${node.input |> nodeOf |> describeNode} -> ${
          node.output |> nodeOf |> describeNode
        })";
      atom = node.name;
      scalar = describeScalar node.value;
      bound = "${
        std.Attrs.get node.op {
          lt = "<";
          lte = "<=";
          gt = ">";
          gte = ">=";
          ne = "!=";
          match = "=~";
          notMatch = "!~";
        }
        |> std.Option.unwrapOr node.op
      }${node.value |> nodeOf |> describeNode}";
      refine = node.name;
      named = node.name;
      data = "${node.name}<${node.inner |> nodeOf |> describeNode}>";
      list =
        std.List.isEmpty node.elements && !isNeverNode node.tail
        |> std.Bool.branch "std.List<${node.tail |> nodeOf |> describeNode}>" (
          let
            parts =
              (node.elements |> std.List.map (element: element |> nodeOf |> describeNode))
              ++ (!isNeverNode node.tail |> std.Bool.thenList "...${node.tail |> nodeOf |> describeNode}");
          in
          "[ ${parts |> std.String.join ", "} ]"
        );
      attrs =
        std.Attrs.isEmpty node.fields && std.Attrs.isEmpty node.optional && !isNeverNode node.rest
        |> std.Bool.branch "std.Attrs<${node.rest |> nodeOf |> describeNode}>" (
          let
            reqParts =
              node.fields
              |> std.Attrs.entries
              |> std.List.map ({ name, value }: "${name}: ${value |> nodeOf |> describeNode}");
            optParts =
              node.optional
              |> std.Attrs.entries
              |> std.List.map ({ name, value }: "${name}?: ${value |> nodeOf |> describeNode}");
            restPart =
              [
                {
                  when = isAnyNode node.rest;
                  value = [ "..." ];
                }
                {
                  when = !isNeverNode node.rest;
                  value = [ "...${node.rest |> nodeOf |> describeNode}" ];
                }
              ]
              |> std.Bool.cond [ ];
          in
          "{ ${reqParts ++ optParts ++ restPart |> std.String.join "; "} }"
        );
      and = node.items |> std.List.map (item: item |> nodeOf |> describeNode) |> std.String.join " & ";
      or = node.items |> std.List.map (item: item |> nodeOf |> describeNode) |> std.String.join " | ";
    }
    |> std.Option.unwrapOr "<type>";

  # Bound subsumption: does bound `left` imply bound `right` (`left ⊑ right`)?
  # Matches CUE `internal/core/subsume/value.go:bound` with discrete Integer normalization.
  subBound =
    rawLeft: rawRight:
    let
      left = normIntegerBound rawLeft;
      right = normIntegerBound rawRight;
    in
    valueKindOf left.value == valueKindOf right.value
    && (
      {
        gt =
          left.op == "gte" && (right.value |> std.cmp.lt left.value)
          || left.op == "gt" && (right.value |> std.cmp.lte left.value);
        gte = (left.op == "gt" || left.op == "gte") && (right.value |> std.cmp.lte left.value);
        lt =
          left.op == "lte" && (right.value |> std.cmp.gt left.value)
          || left.op == "lt" && (right.value |> std.cmp.gte left.value);
        lte = (left.op == "lt" || left.op == "lte") && (right.value |> std.cmp.gte left.value);
        ne =
          left.op == "ne" && left.value == right.value
          || left.op == "gte" && (right.value |> std.cmp.lt left.value)
          || left.op == "gt" && (right.value |> std.cmp.lte left.value)
          || left.op == "lt" && (right.value |> std.cmp.gte left.value)
          || left.op == "lte" && (right.value |> std.cmp.gt left.value);
        match = left.op == right.op && left.value == right.value;
        notMatch = left.op == right.op && left.value == right.value;
      }
      .${right.op} or false
    );

  # Subsumption: `sub seen left right` checks `left ⊑ right` (left is more specific than / an instance of right).
  sub =
    seen: rawLeft: rawRight:
    let
      left = nodeOf rawLeft;
      right = nodeOf rawRight;
    in
    [
      {
        when = right.kind == "any" || left.kind == "never";
        value = true;
      }
      {
        when = left.kind == "named" && right.kind == "named";
        value =
          let
            pair = "${left.name}<=${right.name}";
          in
          left.name == right.name
          || (seen |> std.List.contains pair)
          || sub (seen ++ [ pair ]) left.inner right.inner;
      }
      {
        when = left.kind == "or";
        value = left.items |> std.List.all (item: sub seen item rawRight);
      }
      {
        when = right.kind == "and";
        value = right.items |> std.List.all (item: sub seen rawLeft item);
      }
      {
        when = right.kind == "never";
        value = false;
      }
      {
        when = right.kind == "or";
        value =
          (right.items |> std.List.any (item: sub seen rawLeft item))
          || left.kind == "named" && sub seen left.inner rawRight;
      }
      {
        when = left.kind == "and";
        value = left.items |> std.List.any (item: sub seen item rawRight);
      }
      {
        when = left.kind == "named";
        value = sub seen left.inner rawRight;
      }
      {
        when = right.kind == "named";
        value = sub seen rawLeft right.inner;
      }
      {
        when = left.kind == "function" && right.kind == "function";
        value = sub seen right.input left.input && sub seen left.output right.output;
      }
      {
        when = isAnyFn right;
        value =
          isCallable rawLeft
          || left.kind == "attrs" && (left.fields |> hasAnd "__functor" (functor: sub seen functor rawRight));
      }
      {
        when = right.kind == "scalar";
        value = left.kind == "scalar" && sameScalar left.value right.value;
      }
      {
        when = left.kind == "scalar";
        value =
          {
            atom = atomKindOf left.value |> std.Option.mapOr false (std.cmp.eq right.name);
            bound = boundMatches right.op right.value left.value;
            refine = sub seen rawLeft right.super && right.pred left.value;
          }
          .${right.kind} or false;
      }
      {
        when = right.kind == "bound" && right.op == "ne" && isConcrete rawLeft;
        value = boundMatches "ne" right.value rawLeft;
      }
      {
        when = left.kind == "atom" && right.kind == "atom";
        value = left.name == right.name;
      }
      {
        when = left.kind == "bound" && right.kind == "atom";
        value = valueKindOf left.value == right.name;
      }
      {
        when =
          left.kind == "bound"
          && left.op == "ne"
          && right.kind == "list"
          && std.List.isEmpty right.elements
          && isAnyNode right.tail;
        value = std.__builtins.isList left.value;
      }
      {
        when =
          left.kind == "bound"
          && left.op == "ne"
          && right.kind == "attrs"
          && std.Attrs.isEmpty right.fields
          && std.Attrs.isEmpty right.optional
          && isAnyNode right.rest;
        value = std.__builtins.isAttrs left.value && !isLeafAtom left.value;
      }
      {
        when = left.kind == "bound" && right.kind == "bound";
        value = subBound left right;
      }
      {
        when = left.kind == "refine" && right.kind == "refine";
        value = left.name == right.name || sub seen left.super rawRight;
      }
      {
        when = left.kind == "refine";
        value = sub seen left.super rawRight;
      }
      {
        when = right.kind == "refine";
        value = isConcrete rawLeft && sub seen rawLeft right.super && right.pred rawLeft;
      }
      {
        when = left.kind == "data" && right.kind == "data";
        value = left.name == right.name && sub seen left.inner right.inner;
      }
      {
        when = left.kind == "list" && right.kind == "list";
        value =
          let
            leftLength = std.List.length left.elements;
            rightLength = std.List.length right.elements;
          in
          (rightLength |> std.Integer.gt leftLength)
          || isNeverNode right.tail && (leftLength |> std.Integer.gt rightLength)
          |> std.Bool.branch false (
            let
              prefixOk =
                std.List.generate (
                  index:
                  sub seen (std.__builtins.elemAt left.elements index) (std.__builtins.elemAt right.elements index)
                ) rightLength
                |> std.List.all std.Function.id;
              extraCount = leftLength |> std.Integer.sub rightLength;
              extraOk =
                extraCount == 0
                || (
                  std.List.generate (
                    index: sub seen (std.__builtins.elemAt left.elements (rightLength + index)) right.tail
                  ) extraCount
                  |> std.List.all std.Function.id
                );
            in
            prefixOk && extraOk && sub seen left.tail right.tail
          );
      }
      {
        when = left.kind == "attrs" && right.kind == "attrs";
        value =
          let
            reqOk =
              right.fields
              |> std.Attrs.keys
              |> std.List.all (key: left.fields |> hasAnd key (field: sub seen field right.fields.${key}));
            optOk =
              right.optional
              |> std.Attrs.keys
              |> std.List.all (
                key:
                let
                  target = right.optional.${key};
                in
                [
                  {
                    when = left.fields |> std.Attrs.containsKey key;
                    value = sub seen left.fields.${key} target;
                  }
                  {
                    when = left.optional |> std.Attrs.containsKey key;
                    value = sub seen left.optional.${key} target;
                  }
                ]
                |> std.Bool.cond (sub seen left.rest target)
              );
            extraReqOk =
              left.fields
              |> std.Attrs.keys
              |> std.List.filter (
                key: !(right.fields |> std.Attrs.containsKey key) && !(right.optional |> std.Attrs.containsKey key)
              )
              |> std.List.all (key: sub seen left.fields.${key} right.rest);
            extraOptOk =
              left.optional
              |> std.Attrs.keys
              |> std.List.filter (
                key: !(right.fields |> std.Attrs.containsKey key) && !(right.optional |> std.Attrs.containsKey key)
              )
              |> std.List.all (key: sub seen left.optional.${key} right.rest);
          in
          reqOk && optOk && extraReqOk && extraOptOk && sub seen left.rest right.rest;
      }
    ]
    |> std.Bool.cond false;

  # Unify two non-`or`, non-`and` lattice nodes.
  # Returns `Option Value`: `Some unified` when simplified/unified to a single node (including Never),
  # `None` when both constraints are compatible and irreducible (stay in `and`).
  unifyPair =
    rawLeft: rawRight:
    let
      left = nodeOf rawLeft;
      right = nodeOf rawRight;
      # Simplify a pair of bounds during unification (CUE `internal/core/adt/simplify.go:SimplifyBounds`,
      # tightened for strict Integer/Float/String separation).
      simplifyBoundPair =
        rawFirst: rawSecond:
        let
          first = normIntegerBound rawFirst;
          second = normIntegerBound rawSecond;
          isLower = op: op == "gt" || op == "gte";
          isUpper = op: op == "lt" || op == "lte";
          checkOpposite =
            lo: hi:
            [
              {
                when = hi.value |> std.cmp.lt lo.value;
                value = std.Option.Some neverNode;
              }
              {
                when = hi.value == lo.value;
                value = std.Option.Some (lo.op == "gte" && hi.op == "lte" |> std.Bool.branch lo.value neverNode);
              }
            ]
            |> std.Bool.cond std.Option.None;
          tightenNe =
            neBound: other:
            [
              {
                when = other.op == "gte" && neBound.value == other.value;
                value = std.Option.Some (mkLattice {
                  kind = "bound";
                  op = "gt";
                  inherit (other) value;
                });
              }
              {
                when = other.op == "lte" && neBound.value == other.value;
                value = std.Option.Some (mkLattice {
                  kind = "bound";
                  op = "lt";
                  inherit (other) value;
                });
              }
              {
                when = other.op == "ne" && std.__builtins.isBool neBound.value && neBound.value != other.value;
                value = std.Option.Some neverNode;
              }
            ]
            |> std.Bool.cond std.Option.None;
        in
        [
          {
            when = valueKindOf first.value != valueKindOf second.value;
            value = std.Option.Some neverNode;
          }
          {
            when = subBound rawFirst rawSecond;
            value = std.Option.Some (mkLattice rawFirst);
          }
          {
            when = subBound rawSecond rawFirst;
            value = std.Option.Some (mkLattice rawSecond);
          }
          {
            when = first.op == "ne";
            value = tightenNe first second;
          }
          {
            when = second.op == "ne";
            value = tightenNe second first;
          }
          {
            when = isLower first.op && isUpper second.op;
            value = checkOpposite first second;
          }
          {
            when = isUpper first.op && isLower second.op;
            value = checkOpposite second first;
          }
        ]
        |> std.Bool.cond std.Option.None;
      canBeCallable = kind: kind == "attrs" || kind == "data" || kind == "refine";
    in
    [
      {
        when = left.kind == "never" || right.kind == "never";
        value = std.Option.Some neverNode;
      }
      {
        when = left.kind == "any";
        value = std.Option.Some rawRight;
      }
      {
        when = right.kind == "any";
        value = std.Option.Some rawLeft;
      }
      {
        when = sub std.List.empty rawLeft rawRight;
        value = std.Option.Some rawLeft;
      }
      {
        when = sub std.List.empty rawRight rawLeft;
        value = std.Option.Some rawRight;
      }
      {
        when = left.kind == "named";
        value = std.Option.Some (meet left.inner rawRight);
      }
      {
        when = right.kind == "named";
        value = std.Option.Some (meet rawLeft right.inner);
      }
      {
        when = left.kind == "scalar" || right.kind == "scalar";
        value = std.Option.Some neverNode;
      }
      {
        when = left.kind == "bound" && right.kind == "bound";
        value = simplifyBoundPair left right;
      }
      {
        when = left.kind == "function" && right.kind == "function";
        value = std.Option.Some (mkLattice {
          kind = "function";
          input = join left.input right.input;
          output = meet left.output right.output;
        });
      }
      {
        when = isAnyFn left && canBeCallable right.kind || isAnyFn right && canBeCallable left.kind;
        value = std.Option.None;
      }
      {
        when = left.kind == "list" && right.kind == "list";
        value =
          let
            leftLength = std.List.length left.elements;
            rightLength = std.List.length right.elements;
            maxLength = std.Integer.max leftLength rightLength;
            elemAt =
              list: index:
              index
              |> std.Integer.lt (std.List.length list.elements)
              |> std.Bool.branch (list.elements |> std.List.get' index) list.tail;
            unifiedElements = std.List.generate (
              index: meet (elemAt left index) (elemAt right index)
            ) maxLength;
          in
          unifiedElements
          |> std.List.any isNeverNode
          |> std.Bool.branch (std.Option.Some neverNode) (
            std.Option.Some (mkLattice {
              kind = "list";
              elements = unifiedElements;
              tail = meet left.tail right.tail;
            })
          );
      }
      {
        when = left.kind == "attrs" && right.kind == "attrs";
        value =
          let
            lookupIn =
              schema: key:
              [
                {
                  when = schema.fields |> std.Attrs.containsKey key;
                  value = schema.fields.${key};
                }
                {
                  when = schema.optional |> std.Attrs.containsKey key;
                  value = schema.optional.${key};
                }
              ]
              |> std.Bool.cond schema.rest;
            reqKeys = (left.fields |> std.Attrs.keys) ++ (right.fields |> std.Attrs.keys) |> std.List.unique;
            unifiedFields = reqKeys |> std.Attrs.fromKeys (key: meet (lookupIn left key) (lookupIn right key));
            optKeys =
              (left.optional |> std.Attrs.keys) ++ (right.optional |> std.Attrs.keys)
              |> std.List.unique
              |> std.List.filter (key: !(unifiedFields |> std.Attrs.containsKey key));
            unifiedOptional =
              optKeys
              |> std.List.filterMap (
                key:
                let
                  unified = meet (lookupIn left key) (lookupIn right key);
                in
                !isNeverNode unified
                |> std.Bool.thenSome {
                  name = key;
                  value = unified;
                }
              )
              |> std.Attrs.fromEntries;
          in
          unifiedFields
          |> std.Attrs.values
          |> std.List.any isNeverNode
          |> std.Bool.branch (std.Option.Some neverNode) (
            std.Option.Some (mkLattice {
              kind = "attrs";
              fields = unifiedFields;
              optional = unifiedOptional;
              rest = meet left.rest right.rest;
            })
          );
      }
      {
        when = left.kind == "data" && right.kind == "data";
        value =
          left.name != right.name
          |> std.Bool.branch (std.Option.Some neverNode) (
            let
              inner = meet left.inner right.inner;
            in
            isNeverNode inner
            |> std.Bool.branch (std.Option.Some neverNode) (
              std.Option.Some (mkLattice {
                kind = "data";
                inherit (left) name;
                inherit inner;
              })
            )
          );
      }
      {
        when = left.kind == "refine" || right.kind == "refine";
        value =
          let
            superCheck =
              [
                {
                  when = left.kind == "refine" && right.kind == "refine";
                  value = meet left.super right.super;
                }
                {
                  when = left.kind == "refine";
                  value = meet left.super rawRight;
                }
              ]
              |> std.Bool.cond (meet rawLeft right.super);
          in
          isNeverNode superCheck |> std.Bool.thenSome neverNode;
      }
    ]
    |> std.Bool.cond (std.Option.Some neverNode);

  # Join (`⊔`): `left | right`
  join =
    rawRight: rawLeft:
    let
      flattenOr =
        item:
        let
          node = nodeOf item;
        in
        node.kind == "or" |> std.Bool.branch (node.items |> std.List.flatMap flattenOr) [ item ];
      items = flattenOr rawLeft ++ flattenOr rawRight |> std.List.filter (item: !isNeverNode item);
    in
    [
      {
        when = std.List.isEmpty items;
        value = neverNode;
      }
      {
        when = items |> std.List.any isAnyNode;
        value = anyNode;
      }
    ]
    |> std.Bool.cond (
      let
        # Drop any branch subsumed by another branch (`1 | Integer => Integer`).
        deduped =
          items
          |> std.List.fold std.List.empty (
            acc: item:
            acc
            |> std.List.any (existing: sub std.List.empty item existing)
            |> std.Bool.branch acc (
              (acc |> std.List.filter (existing: !sub std.List.empty existing item)) ++ [ item ]
            )
          );
      in
      std.List.length deduped == 1
      |> std.Bool.branch (std.List.head' deduped) (mkLattice {
        kind = "or";
        items = deduped;
      })
    );

  # Meet / unification (`⊓`): `left & right`
  meet =
    rawRight: rawLeft:
    let
      left = nodeOf rawLeft;
      right = nodeOf rawRight;
      flattenAnd =
        item:
        let
          node = nodeOf item;
        in
        node.kind == "and" |> std.Bool.branch (node.items |> std.List.flatMap flattenAnd) [ item ];
      insertConjunct =
        acc: item:
        let
          step =
            remaining: pending: kept:
            std.List.isEmpty remaining
            |> std.Bool.branch (kept ++ [ pending ]) (
              let
                head = std.List.head' remaining;
                tail = std.List.tail' remaining;
              in
              unifyPair head pending
              |> std.Option.mapOr (step tail pending (kept ++ [ head ])) (
                merged: isNeverNode merged |> std.Bool.branch [ neverNode ] (step tail merged kept)
              )
            );
        in
        acc |> std.List.any isNeverNode |> std.Bool.branch [ neverNode ] (step acc item std.List.empty);
    in
    [
      {
        when = left.kind == "never" || right.kind == "never";
        value = neverNode;
      }
      {
        when = left.kind == "any";
        value = rawRight;
      }
      {
        when = right.kind == "any";
        value = rawLeft;
      }
      {
        when = sub std.List.empty rawLeft rawRight;
        value = rawLeft;
      }
      {
        when = sub std.List.empty rawRight rawLeft;
        value = rawRight;
      }
      {
        when = left.kind == "or";
        value =
          left.items
          |> std.List.map (item: meet rawRight item)
          |> std.List.fold neverNode (acc: item: acc |> join item);
      }
      {
        when = right.kind == "or";
        value =
          right.items
          |> std.List.map (item: meet item rawLeft)
          |> std.List.fold neverNode (acc: item: acc |> join item);
      }
    ]
    |> std.Bool.cond (
      let
        reduced = flattenAnd rawLeft ++ flattenAnd rawRight |> std.List.fold std.List.empty insertConjunct;
      in
      [
        {
          when = std.List.isEmpty reduced;
          value = anyNode;
        }
        {
          when = reduced |> std.List.any isNeverNode;
          value = neverNode;
        }
        {
          when = std.List.length reduced == 1;
          value = std.List.head' reduced;
        }
      ]
      |> std.Bool.cond (mkLattice {
        kind = "and";
        items = reduced;
      })
    );

  unwrapNode =
    node: value:
    {
      data = tag.payloadOf value;
      named = unwrapNode (nodeOf node.inner) value;
    }
    .${node.kind} or value;

  formatError =
    {
      path,
      expected,
      got,
      reason,
    }:
    let
      prefix = std.List.isEmpty path |> std.Bool.branch "" "at .${path |> std.String.join "."}: ";
    in
    "${prefix}${reason} (expected ${expected}, got ${got})";
in
{
  Value =
    std.document ''
      CUE-style structural value lattice (`std.Never` `⊥` ⊑ ... ⊑ `std.Any` `⊤`, conforms to `std.Lattice`) with no value/type split.

      Abstract nodes carry `{ __lattice; }` (inherited via Self `value-` parents as internal `__`-prefixed slots), while concrete values sit directly in the lattice.
      Lattice ops: `top`, `bottom`, `lte` (`⊑`), `gte` (`⊒`), `eq` (`≡`), `meet` (`⊓`), `join` (`⊔`), `meetAll`, `joinAll`, `disjoint`, `isNever`, `isAny`, `isConcrete`, `isLattice`.
      Constructors: `Atom`, `Bound.{lt,lte,gt,gte,ne,match,notMatch}`, `Function`, `Attrs`, `List`, `Variant`, `Unit`, `Data`, `Refine`, `Named`, `Parameterized`.
      Transforms & validation: `open`, `close`, `Abstract`, `abstract`, `interfaceOf`, `implements`, `validate`, `formatError`, `check`, `check'`, `unwrap`, `unwrap'`, `describe`.
    ''
    <| std.object (
      self:
      std.test.suite {
        lattice- = (std.metadataOf' std.Lattice).std.test.spec;
        target = self;
        values = [
          std.Never
          std.Any
          std.Integer
          std.Float
          (std.Integer |> self.join std.Float)
          std.String
          1
          "hi"
          (self.Bound.gte 0)
          (self.Bound.lte 10)
          (self.Bound.gte 0 |> self.meet (self.Bound.lte 10))
          (std.Integer |> self.join std.String)
          ({ a = std.Integer; } |> self.open)
          { a = 1; }
        ];

        cases = {
          meetJoinReducibles =
            (
              self.Meet.concat [
                std.Any
                std.Integer
                (self.Bound.gt 0)
              ]
              |> self.eq (self.Bound.gt 0)
            )
            && (
              self.Join.concat [
                std.Never
                1
                2
              ]
              |> self.eq (1 |> self.join 2)
            )
            |> std.test.ok;
          validatePath =
            let
              schema = {
                server = {
                  port = std.Integer |> self.meet (self.Bound.gte 1) |> self.meet (self.Bound.lte 65535);
                };
              };
              err = { server.port = 99999; } |> self.validate schema |> std.Result.unwrapErr';
            in
            err.path
            |> std.test.eq [
              "server"
              "port"
            ];

          callableFunctor =
            let
              functorAttrs = {
                a = 1;
                __functor = self: value: value + self.a;
              };
              schema = std.Function |> self.meet ({ a = std.Integer; } |> self.open);
            in
            (functorAttrs |> self.lte schema)
            && ({ __functor = std.Function; } |> self.open |> self.lte std.Function)
            && (std.Function |> self.disjoint std.Integer)
            |> std.test.ok;

          typedFunctionContract =
            let
              addOne = std.Function.of std.Integer std.Integer (value: value + 1);
              badOutput = std.Function.of std.Integer std.Integer std.Integer.toString;
            in
            {
              subtyping =
                addOne 41 == 42
                && (addOne |> self.lte (std.Function std.Integer std.Integer))
                && (addOne |> self.lte (std.Function std.Integer std.Any))
                && (addOne |> self.lte std.Function)
                && (std.Function std.Any std.Integer |> self.lte (std.Function std.Integer std.Any))
                && !(std.Function std.Integer std.Any |> self.lte (std.Function std.Any std.Integer))
                |> std.test.ok;
              badInputThrows = std.test.throws (addOne "nope");
              badOutputThrows = std.test.throws (badOutput 1);
            };

          predicatesAndHelpers = {
            isNeverTrue = self.isNever std.Never |> std.test.ok;
            isNeverFalse = !self.isNever std.Integer |> std.test.ok;
            isAnyTrue = self.isAny std.Any |> std.test.ok;
            isAnyFalse = !self.isAny std.Integer |> std.test.ok;
            isConcreteTrue =
              self.isConcrete {
                a = [
                  1
                  "hi"
                ];
              }
              |> std.test.ok;
            isConcreteFalse = !self.isConcrete { a = std.Integer; } |> std.test.ok;
            isLatticeTrue = self.isLattice std.Integer |> std.test.ok;
            isLatticeFalse = !self.isLattice 42 |> std.test.ok;
            checkOk = 42 |> self.check std.Integer |> std.test.eq (std.Option.Some 42);
            checkBad = "hi" |> self.check std.Integer |> std.test.eq std.Option.None;
            checkThrows = std.test.throws ("hi" |> self.check' std.Integer);
            unwrapOk = std.Option.Some 7 |> self.unwrap std.Option.Some |> std.test.eq (std.Option.Some 7);
            unwrapBad = std.Option.None |> self.unwrap std.Option.Some |> std.test.eq std.Option.None;
            unwrapThrows = std.test.throws (std.Option.None |> self.unwrap' std.Option.Some);
            openCloseAttrs =
              (
                {
                  a = 1;
                  b = 2;
                }
                |> self.lte ({ a = std.Integer; } |> self.open)
              )
              && !(
                {
                  a = 1;
                  b = 2;
                }
                |> self.lte ({ a = std.Integer; } |> self.open |> self.close)
              )
              |> std.test.ok;
            openCloseList =
              (
                [
                  1
                  "x"
                ]
                |> self.lte ([ std.Integer ] |> self.open)
              )
              && !(
                [
                  1
                  2
                ]
                |> self.lte (
                  self.List {
                    elements = [ std.Integer ];
                    tail = std.Integer;
                  }
                  |> self.close
                )
              )
              |> std.test.ok;
            variantMapAndTraverseCases =
              let
                Color = std.Function.fix (
                  colorVariant:
                  self.Variant { inherit (colorVariant) Transparent Gray Rgb; }
                  // {
                    Transparent = self.Unit "test.Color.Transparent";
                    Gray = self.Data "test.Color.Gray" std.Integer;
                    Rgb = self.Data "test.Color.Rgb" std.String;
                  }
                );
              in
              {
                mapsAndTraverses =
                  (Color.Gray 10 |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Gray 20
                  && (Color.Rgb "abc" |> Color.mapCases { Rgb = std.String.toUpper; }) == Color.Rgb "ABC"
                  && (Color.Transparent |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Transparent
                  &&
                    (Color.Gray 10 |> Color.traverseCases std.Option { Gray = value: std.Option.Some (value + 1); })
                    == std.Option.Some (Color.Gray 11)
                  &&
                    (Color.Transparent |> Color.traverseCases std.Option { Gray = value: std.Option.Some (value + 1); })
                    == std.Option.Some Color.Transparent
                  |> std.test.ok;
                unknownCaseThrows = std.test.throws (
                  Color.Transparent |> Color.mapCases { Unknown = std.Function.id; }
                );
              };
          };
        };
      }
      <| {
        Atom =
          name:
          mkLattice {
            kind = "atom";
            inherit name;
          };

        Function =
          input: output:
          mkLattice {
            kind = "function";
            inherit input output;
          };

        Bound =
          let
            mkOrder =
              op: value:
              mkLattice {
                kind = "bound";
                inherit op value;
              }
              |>
                std.throwIf (!isOrderable value)
                  "std.Value.Bound.${op}: expected orderable Integer, Float, or String, got ${
                    value |> nodeOf |> describeNode
                  }";
            mkRegex =
              op: value:
              mkLattice {
                kind = "bound";
                inherit op value;
              }
              |> std.throwIf (
                !(value |> std.Value.lte std.String)
              ) "std.Value.Bound.${op}: expected regex String, got ${value |> nodeOf |> describeNode}";
          in
          {
            lt = mkOrder "lt";
            lte = mkOrder "lte";
            gt = mkOrder "gt";
            gte = mkOrder "gte";
            ne =
              value:
              mkLattice {
                kind = "bound";
                op = "ne";
                inherit value;
              }
              |>
                std.throwIf (!isConcrete value || valueKindOf value == "std.Function")
                  "std.Value.Bound.ne: expected concrete non-function value, got ${value |> nodeOf |> describeNode}";
            match = mkRegex "match";
            notMatch = mkRegex "notMatch";
          };

        Refine =
          name: pred: super:
          mkLattice {
            kind = "refine";
            inherit name pred super;
          };

        Named =
          name: inner:
          (
            inner
            |> std.Attrs.containsKey "match"
            |> std.Bool.thenAttrs {
              inherit (inner)
                match
                matchOr
                mapCases
                traverseCases
                ;
            }
          )
          // mkLattice {
            kind = "named";
            inherit name inner;
          };

        Unit = tag.unit;

        Data =
          name: defaultValue:
          std.callable (tag.data name)
          // mkLattice {
            kind = "data";
            inherit name;
            inner = defaultValue;
          };

        Parameterized =
          let
            mapReturn =
              fn: value:
              std.__builtins.isFunction value
              |> std.Bool.branch (argument: mapReturn fn (value argument)) (fn value);
          in
          default: fn: default fn // std.callable.withSelf (self: mapReturn (result: self // result) fn);

        Attrs =
          {
            fields ? { },
            optional ? { },
            rest ? neverNode,
          }:
          mkLattice {
            kind = "attrs";
            fields = fields |> std.Attrs.keys |> std.Attrs.fromKeys (name: fields.${name});
            optional = optional |> std.Attrs.keys |> std.Attrs.fromKeys (name: optional.${name});
            inherit rest;
          };

        List =
          {
            elements ? std.List.empty,
            tail ? neverNode,
          }:
          mkLattice {
            kind = "list";
            inherit elements tail;
          };

        open =
          value:
          let
            node = nodeOf value;
          in
          std.Attrs.get node.kind {
            attrs = mkLattice (node // { rest = isNeverNode node.rest |> std.Bool.branch anyNode node.rest; });
            list = mkLattice (node // { tail = isNeverNode node.tail |> std.Bool.branch anyNode node.tail; });
          }
          |> std.Option.unwrapOr value;

        close =
          value:
          let
            node = nodeOf value;
          in
          std.Attrs.get node.kind {
            attrs = mkLattice (node // { rest = neverNode; });
            list = mkLattice (node // { tail = neverNode; });
          }
          |> std.Option.unwrapOr value;

        Variant =
          cases:
          let
            names = cases |> std.Attrs.keys;
            node = {
              kind = "or";
              items = cases |> std.Attrs.values;
            };
            dispatch =
              fallback: handlers: value:
              let
                unknown =
                  handlers |> std.Attrs.keys |> std.List.filter (name: !(cases |> std.Attrs.containsKey name));
                matched = names |> std.List.filter (name: sub std.List.empty value cases.${name});
                name = std.__builtins.head matched;
              in
              (
                handlers
                |> std.Attrs.containsKey name
                |> std.Bool.branch (handlers.${name} (unwrapNode (nodeOf cases.${name}) value)) (fallback value)
              )
              |> std.throwIf (
                std.List.length matched |> std.Integer.gt 1
              ) "std.Value.Variant.match: ambiguous match across [${matched |> std.String.join ", "}]"
              |> std.throwIf (std.List.isEmpty matched) "std.Value.Variant.match: expected ${describeNode node}, got ${
                value |> nodeOf |> describeNode
              }"
              |>
                std.throwIf (!std.List.isEmpty unknown)
                  "std.Value.Variant.match: unknown variant handlers [${unknown |> std.String.join ", "}]";
            wrapCase =
              name: (nodeOf cases.${name}).kind == "data" |> std.Bool.branch cases.${name} std.Function.id;
          in
          mkLattice node
          // {
            match =
              handlers: value:
              let
                missing = names |> std.List.filter (name: !(handlers |> std.Attrs.containsKey name));
              in
              dispatch (std.Function.const (throw "unreachable")) handlers value
              |> std.throwIf (
                !std.List.isEmpty missing
              ) "std.Value.Variant.match: non-exhaustive handlers, missing [${missing |> std.String.join ", "}]";

            matchOr = dispatch;

            mapCases =
              handlers:
              dispatch std.Function.id (
                handlers
                |> std.Attrs.imap (
                  name: fn: value:
                  wrapCase name (fn value)
                )
              );

            traverseCases =
              applicable: handlers:
              dispatch applicable.pure (
                handlers
                |> std.Attrs.imap (
                  name: fn: value:
                  fn value |> applicable.map (wrapCase name)
                )
              );
          };

        lattice- = std.Lattice;

        top = anyNode;
        bottom = neverNode;
        lte = super: value: sub std.List.empty value super;
        inherit meet join;

        Abstract = abstractUnit;

        abstract =
          std.document
            "Declares a required abstract trait slot carrying `std.Value.requires = schema` in mirror metadata."
            (schema: std.metadata { std.Value.requires = schema; } <| abstractUnit);

        interfaceOf =
          interface:
          interface
          |> std.mirrorOf
          |> std.Option.mapOr interface (
            { slots, ... }:
            let
              fields =
                slots
                |> std.Attrs.filterMap (
                  slot:
                  slot ? metadata && slot.metadata ? std.Value.requires
                  |> std.Bool.thenSome slot.metadata.std.Value.requires
                );
            in
            self.Attrs {
              inherit fields;
              rest = anyNode;
            }
          );

        implements =
          interface: object:
          let
            schema = self.interfaceOf interface;
            target = object |> std.Function.applyIfBy std.isObject (std.Attrs.map std.Function.id);
            node = nodeOf schema;
            noAbstract =
              node.kind != "attrs"
              || (
                node.fields
                |> std.Attrs.keys
                |> std.List.all (name: (target |> std.Attrs.containsKey name) && target.${name} != abstractUnit)
              );
          in
          noAbstract && sub std.List.empty target schema;

        isNever = isNeverNode;
        isAny = isAnyNode;
        disjoint = other: value: value |> meet other |> isNeverNode;
        inherit isConcrete isLattice;

        validate =
          let
            validateAt =
              path: super: value:
              let
                pathLabel = std.List.isEmpty path |> std.Bool.branch "." ".${path |> std.String.join "."}";
                expectedNode = nodeOf super;
                actualNode = nodeOf value;
                fail =
                  reason:
                  std.Result.Err {
                    inherit path reason;
                    expected = describeNode expectedNode;
                    got = describeNode actualNode;
                  };
              in
              [
                {
                  when = sub std.List.empty value super;
                  value = std.Result.Ok value;
                }
                {
                  when = expectedNode.kind == "named";
                  value = validateAt path expectedNode.inner value;
                }
                {
                  when = expectedNode.kind == "and";
                  value =
                    expectedNode.items
                    |> std.List.fold (std.Result.Ok value) (
                      acc: item: acc |> std.Result.flatMap (_: validateAt path item value)
                    );
                }
                {
                  when =
                    expectedNode.kind == "data" && actualNode.kind == "data" && actualNode.name == expectedNode.name;
                  value =
                    validateAt (path ++ [ expectedNode.name ]) expectedNode.inner actualNode.inner
                    |> std.Result.map (std.Function.const value);
                }
                {
                  when = expectedNode.kind == "list" && actualNode.kind == "list";
                  value =
                    let
                      actualLength = std.List.length actualNode.elements;
                      expectedLength = std.List.length expectedNode.elements;
                    in
                    [
                      {
                        when = expectedLength |> std.Integer.gt actualLength;
                        value = fail "expected at least ${std.Integer.toString expectedLength} elements, got ${std.Integer.toString actualLength}";
                      }
                      {
                        when = isNeverNode expectedNode.tail && (actualLength |> std.Integer.gt expectedLength);
                        value = fail "expected exactly ${std.Integer.toString expectedLength} elements, got ${std.Integer.toString actualLength}";
                      }
                    ]
                    |> std.Bool.cond (
                      std.List.generate (
                        index:
                        let
                          expectedElem =
                            index
                            |> std.Integer.lt expectedLength
                            |> std.Bool.branch (expectedNode.elements |> std.List.get' index) expectedNode.tail;
                        in
                        validateAt (path ++ [ "[${std.Integer.toString index}]" ]) expectedElem (
                          actualNode.elements |> std.List.get' index
                        )
                      ) actualLength
                      |> std.List.fold (std.Result.Ok value) (
                        acc: result: acc |> std.Result.flatMap (_: result |> std.Result.map (std.Function.const value))
                      )
                    );
                }
                {
                  when = expectedNode.kind == "attrs" && actualNode.kind == "attrs";
                  value =
                    let
                      checkReq =
                        expectedNode.fields
                        |> std.Attrs.keys
                        |> std.List.fold (std.Result.Ok value) (
                          acc: key:
                          acc
                          |> std.Result.flatMap (
                            _:
                            actualNode.fields
                            |> std.Attrs.containsKey key
                            |>
                              std.Bool.branch
                                (
                                  validateAt (path ++ [ key ]) expectedNode.fields.${key} actualNode.fields.${key}
                                  |> std.Result.map (std.Function.const value)
                                )
                                (
                                  std.Result.Err {
                                    path = path ++ [ key ];
                                    expected = expectedNode.fields.${key} |> nodeOf |> describeNode;
                                    got = "<missing>";
                                    reason = "missing required field '${key}'";
                                  }
                                )
                          )
                        );
                      checkOpt =
                        expectedNode.optional
                        |> std.Attrs.keys
                        |> std.List.fold checkReq (
                          acc: key:
                          acc
                          |> std.Result.flatMap (
                            _:
                            actualNode.fields
                            |> std.Attrs.containsKey key
                            |> std.Bool.branch (
                              validateAt (path ++ [ key ]) expectedNode.optional.${key} actualNode.fields.${key}
                              |> std.Result.map (std.Function.const value)
                            ) (std.Result.Ok value)
                          )
                        );
                      checkExtra =
                        actualNode.fields
                        |> std.Attrs.keys
                        |> std.List.filter (
                          key:
                          !(expectedNode.fields |> std.Attrs.containsKey key)
                          && !(expectedNode.optional |> std.Attrs.containsKey key)
                        )
                        |> std.List.fold checkOpt (
                          acc: key:
                          acc
                          |> std.Result.flatMap (
                            _:
                            isNeverNode expectedNode.rest
                            |>
                              std.Bool.branch
                                (std.Result.Err {
                                  path = path ++ [ key ];
                                  expected = "<disallowed>";
                                  got = actualNode.fields.${key} |> nodeOf |> describeNode;
                                  reason = "unexpected field '${key}' in closed attrs";
                                })
                                (
                                  validateAt (path ++ [ key ]) expectedNode.rest actualNode.fields.${key}
                                  |> std.Result.map (std.Function.const value)
                                )
                          )
                        );
                    in
                    checkExtra;
                }
              ]
              |> std.Bool.cond (fail "value mismatch")
              |> org.nixos.nix.eval.addErrorContext "while validating ${pathLabel}";
          in
          super: value: validateAt std.List.empty super value;

        inherit formatError;

        check = schema: value: sub std.List.empty value schema |> std.Bool.thenSome value;

        check' =
          schema: value:
          sub std.List.empty value schema
          |> std.Bool.branch value (
            value
            |> self.validate schema
            |> std.Result.match {
              Ok = std.Function.id;
              Err = err: throw (formatError err);
            }
          )
          |> org.nixos.nix.eval.addErrorContext "while checking value against ${
            self.describe schema |> org.nixos.nix.String.discardContext
          }";

        unwrap =
          schema: value:
          sub std.List.empty value schema |> std.Bool.thenSome (unwrapNode (nodeOf schema) value);

        unwrap' =
          schema: value:
          unwrapNode (nodeOf schema) value
          |> std.throwIf (
            !sub std.List.empty value schema
          ) "std.Value.unwrap': expected ${self.describe schema}"
          |> org.nixos.nix.eval.addErrorContext "while unwrapping value as ${
            self.describe schema |> org.nixos.nix.String.discardContext
          }";

        describe = value: value |> nodeOf |> describeNode;
      }
    );

  Any =
    std.document ''
      Top of the value lattice (`⊤`); subsumes every value.
    ''
    <| anyNode;

  Never =
    std.document ''
      Bottom of the value lattice (`⊥`); subsumes no values.
    ''
    <| neverNode;

  Unit =
    std.document ''
      Single-inhabitant unit value (used by `Producer.void` and `FallbackEmpty.guard` instead of `null`).
    ''
    <| tag.unit "std.Unit";
}
