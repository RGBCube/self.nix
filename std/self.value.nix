{ std, org }:
let
  hasAnd =
    name: pred: attrs:
    (attrs ? ${name}) && pred attrs.${name};

  isLeafAtom = value: !std.isObject value && std.isAtom value;

  isLattice =
    value: value |> hasAnd "__lattice" (lattice: lattice |> hasAnd "kind" std.__builtins.isString);

  isCallable =
    value: std.__builtins.isFunction value || (value |> hasAnd "__functor" std.__builtins.isFunction);

  mkLattice = node: {
    __lattice = node // {
      __tag = "std.Value.Lattice";
    };
  };

  neverNode = mkLattice { kind = "never"; };
  anyNode = mkLattice { kind = "any"; };
  abstractUnit = {
    __tag = "std.Value.Abstract";
  };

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
  normIntegerBound =
    bound:
    if std.__builtins.isInt bound.value then
      if bound.op == "gt" then
        bound
        // {
          op = "gte";
          value = bound.value + 1;
        }
      else if bound.op == "lt" then
        bound
        // {
          op = "lte";
          value = bound.value |> std.Integer.sub 1;
        }
      else
        bound
    else
      bound;

  boundMatches =
    op: right: left:
    if op == "match" then
      std.__builtins.isString left && (left |> std.String.match right) != std.Option.None
    else if op == "notMatch" then
      std.__builtins.isString left && (left |> std.String.match right) == std.Option.None
    else if valueKindOf left != valueKindOf right then
      false
    else
      std.Attrs.get op {
        lt = left |> std.cmp.lt right;
        lte = left |> std.cmp.lte right;
        gt = left |> std.cmp.gt right;
        gte = left |> std.cmp.gte right;
        ne = left != right;
      }
      |> std.Option.unwrapOr false;

  isConcrete =
    value:
    if isLattice value then
      false
    else if (value ? __tag) && (value ? __value) then
      isConcrete value.__value
    else if isLeafAtom value then
      true
    else if std.__builtins.isList value then
      value |> std.List.all isConcrete
    else if std.__builtins.isAttrs value then
      value |> std.Attrs.keys |> std.List.all (name: isConcrete value.${name})
    else
      true;

  nodeOf =
    value:
    if isLattice value then
      value.__lattice
    else if (value ? __tag) && (value ? __value) then
      {
        kind = "data";
        name = value.__tag;
        inner = value.__value;
      }
    else if std.__builtins.isAttrs value && !isLeafAtom value then
      {
        kind = "attrs";
        fields = value |> std.Attrs.keys |> std.Attrs.fromKeys (name: value.${name});
        optional = { };
        rest = neverNode;
      }
    else if std.__builtins.isList value then
      {
        kind = "list";
        elements = value;
        tail = neverNode;
      }
    else
      {
        kind = "scalar";
        inherit value;
      };

  isNeverNode = value: (nodeOf value).kind == "never";
  isAnyNode = value: (nodeOf value).kind == "any";
  isAnyFn = node: node.kind == "function" && isNeverNode node.input && isAnyNode node.output;

  describeScalar =
    value:
    if
      std.__builtins.isInt value
      || std.__builtins.isFloat value
      || std.__builtins.isBool value
      || std.__builtins.isString value
      || std.__builtins.isNull value
    then
      std.__builtins.toJSON value
    else if std.__builtins.isPath value then
      org.nixos.nix.Path.toString value
    else if std.__builtins.isFunction value then
      let
        arguments = std.Function.arguments value;
      in
      if std.Attrs.isEmpty arguments then
        "<lambda>"
      else
        "<lambda { ${
          arguments
          |> std.Attrs.entries
          |> std.List.map ({ name, value }: "${name}${value |> std.Bool.thenString "?"}")
          |> std.String.join ", "
        } }>"
    else if value |> hasAnd "__tag" std.__builtins.isString then
      value.__tag
    else if std.isObject value then
      "<object>"
    else if isLeafAtom value then
      "<${value |> std.Attrs.get "type" |> std.Option.unwrapOr "atom"}${
        value |> std.Attrs.get "name" |> std.Option.mapOr "" (name: " ${name}")
      }>"
    else
      "<value>";

  describeNode =
    node:
    if node.kind == "never" then
      "std.Never"
    else if node.kind == "any" then
      "std.Any"
    else if node.kind == "function" then
      if isNeverNode node.input && isAnyNode node.output then
        "std.Function"
      else
        "(${node.input |> nodeOf |> describeNode} -> ${node.output |> nodeOf |> describeNode})"
    else if node.kind == "atom" then
      node.name
    else if node.kind == "scalar" then
      describeScalar node.value
    else if node.kind == "bound" then
      "${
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
      }${node.value |> nodeOf |> describeNode}"
    else if node.kind == "refine" || node.kind == "named" then
      node.name
    else if node.kind == "data" then
      "${node.name}<${node.inner |> nodeOf |> describeNode}>"
    else if node.kind == "list" then
      if std.List.isEmpty node.elements && !isNeverNode node.tail then
        "std.List<${node.tail |> nodeOf |> describeNode}>"
      else
        let
          parts =
            (node.elements |> std.List.map (element: element |> nodeOf |> describeNode))
            ++ (if !isNeverNode node.tail then [ "...${node.tail |> nodeOf |> describeNode}" ] else [ ]);
        in
        "[ ${parts |> std.String.join ", "} ]"
    else if node.kind == "attrs" then
      if std.Attrs.isEmpty node.fields && std.Attrs.isEmpty node.optional && !isNeverNode node.rest then
        "std.Attrs<${node.rest |> nodeOf |> describeNode}>"
      else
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
            if isAnyNode node.rest then
              [ "..." ]
            else if !isNeverNode node.rest then
              [ "...${node.rest |> nodeOf |> describeNode}" ]
            else
              [ ];
        in
        "{ ${(reqParts ++ optParts ++ restPart) |> std.String.join "; "} }"
    else if node.kind == "and" then
      node.items |> std.List.map (item: item |> nodeOf |> describeNode) |> std.String.join " & "
    else if node.kind == "or" then
      node.items |> std.List.map (item: item |> nodeOf |> describeNode) |> std.String.join " | "
    else
      "<type>";

  # Bound subsumption: does bound `left` imply bound `right` (`left ⊑ right`)?
  # Matches CUE `internal/core/subsume/value.go:bound` with discrete Integer normalization.
  subBound =
    rawLeft: rawRight:
    let
      left = normIntegerBound rawLeft;
      right = normIntegerBound rawRight;
    in
    if valueKindOf left.value != valueKindOf right.value then
      false
    else if right.op == "gt" then
      (left.op == "gte" && (right.value |> std.cmp.lt left.value))
      || (left.op == "gt" && (right.value |> std.cmp.lte left.value))
    else if right.op == "gte" then
      (left.op == "gt" || left.op == "gte") && (right.value |> std.cmp.lte left.value)
    else if right.op == "lt" then
      (left.op == "lte" && (right.value |> std.cmp.gt left.value))
      || (left.op == "lt" && (right.value |> std.cmp.gte left.value))
    else if right.op == "lte" then
      (left.op == "lt" || left.op == "lte") && (right.value |> std.cmp.gte left.value)
    else if right.op == "ne" then
      (left.op == "ne" && left.value == right.value)
      || (left.op == "gte" && (right.value |> std.cmp.lt left.value))
      || (left.op == "gt" && (right.value |> std.cmp.lte left.value))
      || (left.op == "lt" && (right.value |> std.cmp.gte left.value))
      || (left.op == "lte" && (right.value |> std.cmp.gt left.value))
    else if right.op == "match" || right.op == "notMatch" then
      left.op == right.op && left.value == right.value
    else
      false;

  # Subsumption: `sub seen left right` checks `left ⊑ right` (left is more specific than / an instance of right).
  sub =
    seen: rawLeft: rawRight:
    let
      left = nodeOf rawLeft;
      right = nodeOf rawRight;
    in
    if right.kind == "any" || left.kind == "never" then
      true
    else if left.kind == "named" && right.kind == "named" then
      let
        pair = "${left.name}<=${right.name}";
      in
      left.name == right.name
      || (seen |> std.List.contains pair)
      || sub (seen ++ [ pair ]) left.inner right.inner
    else if left.kind == "or" then
      left.items |> std.List.all (item: sub seen item rawRight)
    else if right.kind == "and" then
      right.items |> std.List.all (item: sub seen rawLeft item)
    else if right.kind == "never" then
      false
    else if right.kind == "or" then
      (right.items |> std.List.any (item: sub seen rawLeft item))
      || (left.kind == "named" && sub seen left.inner rawRight)
    else if left.kind == "and" then
      left.items |> std.List.any (item: sub seen item rawRight)
    else if left.kind == "named" then
      sub seen left.inner rawRight
    else if right.kind == "named" then
      sub seen rawLeft right.inner
    else if left.kind == "function" && right.kind == "function" then
      sub seen right.input left.input && sub seen left.output right.output
    else if isAnyFn right then
      isCallable rawLeft
      || (
        left.kind == "attrs" && (left.fields |> hasAnd "__functor" (functor: sub seen functor rawRight))
      )
    else if right.kind == "scalar" then
      left.kind == "scalar" && sameScalar left.value right.value
    else if left.kind == "scalar" then
      if right.kind == "atom" then
        atomKindOf left.value |> std.Option.mapOr false (std.cmp.eq right.name)
      else if right.kind == "bound" then
        boundMatches right.op right.value left.value
      else if right.kind == "refine" then
        sub seen rawLeft right.super && right.pred left.value
      else
        false
    else if right.kind == "bound" && right.op == "ne" && isConcrete rawLeft then
      boundMatches "ne" right.value rawLeft
    else if left.kind == "atom" && right.kind == "atom" then
      left.name == right.name
    else if left.kind == "bound" && right.kind == "atom" then
      valueKindOf left.value == right.name
    else if
      left.kind == "bound"
      && left.op == "ne"
      && right.kind == "list"
      && std.List.isEmpty right.elements
      && isAnyNode right.tail
    then
      std.__builtins.isList left.value
    else if
      left.kind == "bound"
      && left.op == "ne"
      && right.kind == "attrs"
      && std.Attrs.isEmpty right.fields
      && std.Attrs.isEmpty right.optional
      && isAnyNode right.rest
    then
      std.__builtins.isAttrs left.value && !isLeafAtom left.value
    else if left.kind == "bound" && right.kind == "bound" then
      subBound left right
    else if left.kind == "refine" && right.kind == "refine" then
      left.name == right.name || sub seen left.super rawRight
    else if left.kind == "refine" then
      sub seen left.super rawRight
    else if right.kind == "refine" then
      isConcrete rawLeft && sub seen rawLeft right.super && right.pred rawLeft
    else if left.kind == "data" && right.kind == "data" then
      left.name == right.name && sub seen left.inner right.inner
    else if left.kind == "list" && right.kind == "list" then
      let
        leftLength = std.List.length left.elements;
        rightLength = std.List.length right.elements;
      in
      if
        (rightLength |> std.Integer.gt leftLength)
        || (isNeverNode right.tail && (leftLength |> std.Integer.gt rightLength))
      then
        false
      else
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
    else if left.kind == "attrs" && right.kind == "attrs" then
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
            if left.fields |> std.Attrs.containsKey key then
              sub seen left.fields.${key} target
            else if left.optional |> std.Attrs.containsKey key then
              sub seen left.optional.${key} target
            else
              sub seen left.rest target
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
      reqOk && optOk && extraReqOk && extraOptOk && sub seen left.rest right.rest
    else
      false;

  # Unify two non-`or`, non-`and` lattice nodes.
  # Returns `Option Value`: `Some unified` if simplified/unified to a single node (including Never),
  # `None` if both constraints are compatible and irreducible (stay in `and`).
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
            if hi.value |> std.cmp.lt lo.value then
              std.Option.Some neverNode
            else if hi.value == lo.value then
              if lo.op == "gte" && hi.op == "lte" then std.Option.Some lo.value else std.Option.Some neverNode
            else
              std.Option.None;
          tightenNe =
            neBound: other:
            if other.op == "gte" && neBound.value == other.value then
              std.Option.Some (mkLattice {
                kind = "bound";
                op = "gt";
                inherit (other) value;
              })
            else if other.op == "lte" && neBound.value == other.value then
              std.Option.Some (mkLattice {
                kind = "bound";
                op = "lt";
                inherit (other) value;
              })
            else if other.op == "ne" && std.__builtins.isBool neBound.value && neBound.value != other.value then
              std.Option.Some neverNode
            else
              std.Option.None;
        in
        if valueKindOf first.value != valueKindOf second.value then
          std.Option.Some neverNode
        else if subBound rawFirst rawSecond then
          std.Option.Some (mkLattice rawFirst)
        else if subBound rawSecond rawFirst then
          std.Option.Some (mkLattice rawSecond)
        else if first.op == "ne" then
          tightenNe first second
        else if second.op == "ne" then
          tightenNe second first
        else if isLower first.op && isUpper second.op then
          checkOpposite first second
        else if isUpper first.op && isLower second.op then
          checkOpposite second first
        else
          std.Option.None;
      canBeCallable = kind: kind == "attrs" || kind == "data" || kind == "refine";
    in
    if left.kind == "never" || right.kind == "never" then
      std.Option.Some neverNode
    else if left.kind == "any" then
      std.Option.Some rawRight
    else if right.kind == "any" then
      std.Option.Some rawLeft
    else if sub std.List.empty rawLeft rawRight then
      std.Option.Some rawLeft
    else if sub std.List.empty rawRight rawLeft then
      std.Option.Some rawRight
    else if left.kind == "named" then
      std.Option.Some (meet left.inner rawRight)
    else if right.kind == "named" then
      std.Option.Some (meet rawLeft right.inner)
    else if left.kind == "scalar" || right.kind == "scalar" then
      std.Option.Some neverNode
    else if left.kind == "bound" && right.kind == "bound" then
      simplifyBoundPair left right
    else if left.kind == "function" && right.kind == "function" then
      std.Option.Some (mkLattice {
        kind = "function";
        input = join left.input right.input;
        output = meet left.output right.output;
      })
    else if
      (isAnyFn left && canBeCallable right.kind) || (isAnyFn right && canBeCallable left.kind)
    then
      std.Option.None
    else if left.kind == "list" && right.kind == "list" then
      let
        leftLength = std.List.length left.elements;
        rightLength = std.List.length right.elements;
        maxLength = std.Integer.max leftLength rightLength;
        elemAt =
          list: index:
          if index |> std.Integer.lt (std.List.length list.elements) then
            list.elements |> std.List.get' index
          else
            list.tail;
        unifiedElements = std.List.generate (
          index: meet (elemAt left index) (elemAt right index)
        ) maxLength;
      in
      if unifiedElements |> std.List.any isNeverNode then
        std.Option.Some neverNode
      else
        std.Option.Some (mkLattice {
          kind = "list";
          elements = unifiedElements;
          tail = meet left.tail right.tail;
        })
    else if left.kind == "attrs" && right.kind == "attrs" then
      let
        lookupIn =
          schema: key:
          if schema.fields |> std.Attrs.containsKey key then
            schema.fields.${key}
          else if schema.optional |> std.Attrs.containsKey key then
            schema.optional.${key}
          else
            schema.rest;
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
            (!isNeverNode unified)
            |> std.Bool.thenSome {
              name = key;
              value = unified;
            }
          )
          |> std.Attrs.fromEntries;
      in
      if unifiedFields |> std.Attrs.values |> std.List.any isNeverNode then
        std.Option.Some neverNode
      else
        std.Option.Some (mkLattice {
          kind = "attrs";
          fields = unifiedFields;
          optional = unifiedOptional;
          rest = meet left.rest right.rest;
        })
    else if left.kind == "data" && right.kind == "data" then
      if left.name != right.name then
        std.Option.Some neverNode
      else
        let
          inner = meet left.inner right.inner;
        in
        if isNeverNode inner then
          std.Option.Some neverNode
        else
          std.Option.Some (mkLattice {
            kind = "data";
            inherit (left) name;
            inherit inner;
          })
    else if left.kind == "refine" || right.kind == "refine" then
      let
        superCheck =
          if left.kind == "refine" && right.kind == "refine" then
            meet left.super right.super
          else if left.kind == "refine" then
            meet left.super rawRight
          else
            meet rawLeft right.super;
      in
      if isNeverNode superCheck then std.Option.Some neverNode else std.Option.None
    else
      std.Option.Some neverNode;

  # Join (`⊔`): `left | right`
  join =
    rawRight: rawLeft:
    let
      flattenOr =
        item:
        let
          node = nodeOf item;
        in
        if node.kind == "or" then node.items |> std.List.flatMap flattenOr else [ item ];
      items = (flattenOr rawLeft ++ flattenOr rawRight) |> std.List.filter (item: !isNeverNode item);
    in
    if std.List.isEmpty items then
      neverNode
    else if items |> std.List.any isAnyNode then
      anyNode
    else
      let
        # Drop any branch subsumed by another branch (`1 | Integer => Integer`).
        deduped =
          items
          |> std.List.fold std.List.empty (
            acc: item:
            if acc |> std.List.any (existing: sub std.List.empty item existing) then
              acc
            else
              (acc |> std.List.filter (existing: !(sub std.List.empty existing item))) ++ [ item ]
          );
      in
      if std.List.length deduped == 1 then
        std.List.head' deduped
      else
        mkLattice {
          kind = "or";
          items = deduped;
        };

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
        if node.kind == "and" then node.items |> std.List.flatMap flattenAnd else [ item ];
      insertConjunct =
        acc: item:
        let
          step =
            remaining: pending: kept:
            if std.List.isEmpty remaining then
              kept ++ [ pending ]
            else
              let
                head = std.List.head' remaining;
                tail = std.List.tail' remaining;
              in
              unifyPair head pending
              |> std.Option.mapOr (step tail pending (kept ++ [ head ])) (
                merged: if isNeverNode merged then [ neverNode ] else step tail merged kept
              );
        in
        if acc |> std.List.any isNeverNode then [ neverNode ] else step acc item std.List.empty;
    in
    if left.kind == "never" || right.kind == "never" then
      neverNode
    else if left.kind == "any" then
      rawRight
    else if right.kind == "any" then
      rawLeft
    else if sub std.List.empty rawLeft rawRight then
      rawLeft
    else if sub std.List.empty rawRight rawLeft then
      rawRight
    else if left.kind == "or" then
      left.items
      |> std.List.map (item: meet rawRight item)
      |> std.List.fold neverNode (acc: item: acc |> join item)
    else if right.kind == "or" then
      right.items
      |> std.List.map (item: meet item rawLeft)
      |> std.List.fold neverNode (acc: item: acc |> join item)
    else
      let
        reduced =
          (flattenAnd rawLeft ++ flattenAnd rawRight) |> std.List.fold std.List.empty insertConjunct;
      in
      if std.List.isEmpty reduced then
        anyNode
      else if reduced |> std.List.any isNeverNode then
        neverNode
      else if std.List.length reduced == 1 then
        std.List.head' reduced
      else
        mkLattice {
          kind = "and";
          items = reduced;
        };

  unwrapNode =
    node: value:
    if node.kind == "data" then
      value.__value
    else if node.kind == "named" then
      unwrapNode (nodeOf node.inner) value
    else
      value;

  formatError =
    {
      path,
      expected,
      got,
      reason,
    }:
    let
      prefix = if std.List.isEmpty path then "" else "at .${path |> std.String.join "."}: ";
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
            (
              (functorAttrs |> self.lte schema)
              && (({ __functor = std.Function; } |> self.open) |> self.lte std.Function)
              && (std.Function |> self.disjoint std.Integer)
            )
            |> std.test.ok;

          typedFunctionContract =
            let
              addOne = std.Function.of std.Integer std.Integer (value: value + 1);
              badOutput = std.Function.of std.Integer std.Integer std.Integer.toString;
            in
            {
              subtyping =
                (
                  (addOne 41) == 42
                  && (addOne |> self.lte (std.Function std.Integer std.Integer))
                  && (addOne |> self.lte (std.Function std.Integer std.Any))
                  && (addOne |> self.lte std.Function)
                  && (std.Function std.Any std.Integer |> self.lte (std.Function std.Integer std.Any))
                  && !(std.Function std.Integer std.Any |> self.lte (std.Function std.Any std.Integer))
                )
                |> std.test.ok;
              badInputThrows = std.test.throws (addOne "nope");
              badOutputThrows = std.test.throws (badOutput 1);
            };

          predicatesAndHelpers = {
            isNeverTrue = (self.isNever std.Never) |> std.test.ok;
            isNeverFalse = !(self.isNever std.Integer) |> std.test.ok;
            isAnyTrue = (self.isAny std.Any) |> std.test.ok;
            isAnyFalse = !(self.isAny std.Integer) |> std.test.ok;
            isConcreteTrue =
              (self.isConcrete {
                a = [
                  1
                  "hi"
                ];
              })
              |> std.test.ok;
            isConcreteFalse = !(self.isConcrete { a = std.Integer; }) |> std.test.ok;
            isLatticeTrue = (self.isLattice std.Integer) |> std.test.ok;
            isLatticeFalse = !(self.isLattice 42) |> std.test.ok;
            checkOk = (42 |> self.check std.Integer) |> std.test.eq (std.Option.Some 42);
            checkBad = ("hi" |> self.check std.Integer) |> std.test.eq std.Option.None;
            checkThrows = std.test.throws ("hi" |> self.check' std.Integer);
            unwrapOk = (std.Option.Some 7 |> self.unwrap std.Option.Some) |> std.test.eq (std.Option.Some 7);
            unwrapBad = (std.Option.None |> self.unwrap std.Option.Some) |> std.test.eq std.Option.None;
            unwrapThrows = std.test.throws (std.Option.None |> self.unwrap' std.Option.Some);
            openCloseAttrs =
              (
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
              )
              |> std.test.ok;
            openCloseList =
              (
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
                  (
                    (Color.Gray 10 |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Gray 20
                    && (Color.Rgb "abc" |> Color.mapCases { Rgb = std.String.toUpper; }) == Color.Rgb "ABC"
                    && (Color.Transparent |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Transparent
                    &&
                      (Color.Gray 10 |> Color.traverseCases std.Option { Gray = value: std.Option.Some (value + 1); })
                      == std.Option.Some (Color.Gray 11)
                    &&
                      (Color.Transparent |> Color.traverseCases std.Option { Gray = value: std.Option.Some (value + 1); })
                      == std.Option.Some Color.Transparent
                  )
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
            (inner |> std.Attrs.containsKey "match")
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

        Unit = name: { __tag = name; };

        Data =
          name: defaultValue:
          std.callable (value: {
            __tag = name;
            __value = value;
          })
          // mkLattice {
            kind = "data";
            inherit name;
            inner = defaultValue;
          };

        Parameterized =
          let
            mapReturn =
              fn: value:
              if std.__builtins.isFunction value then argument: mapReturn fn (value argument) else fn value;
          in
          default: fn:
          (default fn)
          // {
            __functor = self: mapReturn (result: self // result) fn;
          };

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
          if node.kind == "attrs" then
            mkLattice (node // { rest = if isNeverNode node.rest then anyNode else node.rest; })
          else if node.kind == "list" then
            mkLattice (node // { tail = if isNeverNode node.tail then anyNode else node.tail; })
          else
            value;

        close =
          value:
          let
            node = nodeOf value;
          in
          if node.kind == "attrs" then
            mkLattice (node // { rest = neverNode; })
          else if node.kind == "list" then
            mkLattice (node // { tail = neverNode; })
          else
            value;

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
              if !std.List.isEmpty unknown then
                throw "std.Value.Variant.match: unknown variant handlers [${unknown |> std.String.join ", "}]"
              else if std.List.isEmpty matched then
                throw "std.Value.Variant.match: expected ${describeNode node}, got ${
                  value |> nodeOf |> describeNode
                }"
              else if std.List.length matched |> std.Integer.gt 1 then
                throw "std.Value.Variant.match: ambiguous match across [${matched |> std.String.join ", "}]"
              else if handlers |> std.Attrs.containsKey name then
                handlers.${name} (unwrapNode (nodeOf cases.${name}) value)
              else
                fallback value;
            wrapCase = name: if (nodeOf cases.${name}).kind == "data" then cases.${name} else std.Function.id;
          in
          mkLattice node
          // {
            match =
              handlers: value:
              let
                missing = names |> std.List.filter (name: !(handlers |> std.Attrs.containsKey name));
              in
              if !std.List.isEmpty missing then
                throw "std.Value.Variant.match: non-exhaustive handlers, missing [${
                  missing |> std.String.join ", "
                }]"
              else
                dispatch (std.Function.const (throw "unreachable")) handlers value;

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
                  ((slot ? metadata) && (slot.metadata ? std.Value.requires))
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
            target = if std.isObject object then object |> std.Attrs.map std.Function.id else object;
            node = nodeOf schema;
            noAbstract =
              if node.kind == "attrs" then
                node.fields
                |> std.Attrs.keys
                |> std.List.all (name: (target |> std.Attrs.containsKey name) && target.${name} != abstractUnit)
              else
                true;
          in
          noAbstract && sub std.List.empty target schema;

        isNever = isNeverNode;
        isAny = isAnyNode;
        disjoint = other: value: (value |> meet other) |> isNeverNode;
        inherit isConcrete isLattice;

        validate =
          let
            validateAt =
              path: super: value:
              let
                pathLabel = if std.List.isEmpty path then "." else ".${path |> std.String.join "."}";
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
              (
                if sub std.List.empty value super then
                  std.Result.Ok value
                else if expectedNode.kind == "named" then
                  validateAt path expectedNode.inner value
                else if expectedNode.kind == "and" then
                  expectedNode.items
                  |> std.List.fold (std.Result.Ok value) (
                    acc: item: acc |> std.Result.flatMap (_: validateAt path item value)
                  )
                else if
                  expectedNode.kind == "data" && actualNode.kind == "data" && actualNode.name == expectedNode.name
                then
                  validateAt (path ++ [ expectedNode.name ]) expectedNode.inner actualNode.inner
                  |> std.Result.map (std.Function.const value)
                else if expectedNode.kind == "list" && actualNode.kind == "list" then
                  let
                    actualLength = std.List.length actualNode.elements;
                    expectedLength = std.List.length expectedNode.elements;
                  in
                  if expectedLength |> std.Integer.gt actualLength then
                    fail "expected at least ${std.Integer.toString expectedLength} elements, got ${std.Integer.toString actualLength}"
                  else if isNeverNode expectedNode.tail && (actualLength |> std.Integer.gt expectedLength) then
                    fail "expected exactly ${std.Integer.toString expectedLength} elements, got ${std.Integer.toString actualLength}"
                  else
                    std.List.generate (
                      index:
                      let
                        expectedElem =
                          if index |> std.Integer.lt expectedLength then
                            expectedNode.elements |> std.List.get' index
                          else
                            expectedNode.tail;
                      in
                      validateAt (path ++ [ "[${std.Integer.toString index}]" ]) expectedElem (
                        actualNode.elements |> std.List.get' index
                      )
                    ) actualLength
                    |> std.List.fold (std.Result.Ok value) (
                      acc: result: acc |> std.Result.flatMap (_: result |> std.Result.map (std.Function.const value))
                    )
                else if expectedNode.kind == "attrs" && actualNode.kind == "attrs" then
                  let
                    checkReq =
                      expectedNode.fields
                      |> std.Attrs.keys
                      |> std.List.fold (std.Result.Ok value) (
                        acc: key:
                        acc
                        |> std.Result.flatMap (
                          _:
                          if !(actualNode.fields |> std.Attrs.containsKey key) then
                            std.Result.Err {
                              path = path ++ [ key ];
                              expected = expectedNode.fields.${key} |> nodeOf |> describeNode;
                              got = "<missing>";
                              reason = "missing required field '${key}'";
                            }
                          else
                            validateAt (path ++ [ key ]) expectedNode.fields.${key} actualNode.fields.${key}
                            |> std.Result.map (std.Function.const value)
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
                          if actualNode.fields |> std.Attrs.containsKey key then
                            validateAt (path ++ [ key ]) expectedNode.optional.${key} actualNode.fields.${key}
                            |> std.Result.map (std.Function.const value)
                          else
                            std.Result.Ok value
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
                          if isNeverNode expectedNode.rest then
                            std.Result.Err {
                              path = path ++ [ key ];
                              expected = "<disallowed>";
                              got = actualNode.fields.${key} |> nodeOf |> describeNode;
                              reason = "unexpected field '${key}' in closed attrs";
                            }
                          else
                            validateAt (path ++ [ key ]) expectedNode.rest actualNode.fields.${key}
                            |> std.Result.map (std.Function.const value)
                        )
                      );
                  in
                  checkExtra
                else
                  fail "value mismatch"
              )
              |> org.nixos.nix.eval.addErrorContext "while validating ${pathLabel}";
          in
          super: value: validateAt std.List.empty super value;

        inherit formatError;

        check = schema: value: sub std.List.empty value schema |> std.Bool.thenSome value;

        check' =
          schema: value:
          (
            if sub std.List.empty value schema then
              value
            else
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
          (
            unwrapNode (nodeOf schema) value
            |> std.throwIf (
              !(sub std.List.empty value schema)
            ) "std.Value.unwrap': expected ${self.describe schema}"
          )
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
    <| {
      __tag = "std.Unit";
    };
}
