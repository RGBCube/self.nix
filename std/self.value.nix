{ self, std, ... }:
let
  hasAnd =
    name: pred: attrs:
    (attrs |> std.Attrs.containsKey name) && pred attrs.${name};

  isLeafAtom = value: !std.isObject value && std.kernel.isAtom value;

  isLattice = value: value |> hasAnd "__lattice__" (l: l |> hasAnd "kind" builtins.isString);

  isCallable = value: builtins.isFunction value || (value |> hasAnd "__functor" builtins.isFunction);

  mkLattice = __lattice__: { inherit __lattice__; };

  neverNode = mkLattice { kind = "never"; };
  anyNode = mkLattice { kind = "any"; };
  abstractUnit = {
    __tag__ = "std.Value.Abstract";
  };

  # Strict value equality preserving Nix `Int` vs `Float` distinction (`1 != 1.0`).
  sameScalar = a: b: builtins.typeOf a == builtins.typeOf b && a == b;

  atomKindOf =
    value:
    std.Attrs.get (builtins.typeOf value) {
      "null" = "org.nixos.nix.Null";
      bool = "std.Boolean";
      int = "std.Integer";
      float = "std.Float";
      string = "std.String";
      path = "org.nixos.nix.Path";
      lambda = "std.Function";
    };

  valueKindOf = value: atomKindOf value |> std.Option.unwrapOr (builtins.typeOf value);

  isOrderable = v: builtins.isInt v || builtins.isFloat v || builtins.isString v;

  # For Int, normalize strict bounds: `>n` ≡ `>=(n+1)` and `<n` ≡ `<=(n-1)`.
  normIntBound =
    b:
    if builtins.isInt b.value then
      if b.op == "gt" then
        b
        // {
          op = "gte";
          value = b.value + 1;
        }
      else if b.op == "lt" then
        b
        // {
          op = "lte";
          value = b.value - 1;
        }
      else
        b
    else
      b;

  boundMatches =
    op: right: left:
    if op == "match" then
      builtins.isString left && builtins.match right left != null
    else if op == "notMatch" then
      builtins.isString left && builtins.match right left == null
    else if valueKindOf left != valueKindOf right then
      false
    else
      std.Attrs.get op {
        lt = left < right;
        lte = left <= right;
        gt = left > right;
        gte = left >= right;
        ne = left != right;
      }
      |> std.Option.unwrapOr false;

  isConcrete =
    value:
    if isLattice value then
      false
    else if
      (value |> std.Attrs.containsKey "__tag__") && (value |> std.Attrs.containsKey "__value__")
    then
      isConcrete value.__value__
    else if isLeafAtom value then
      true
    else if builtins.isList value then
      value |> std.List.all isConcrete
    else if builtins.isAttrs value then
      std.keysOf value |> std.List.all (name: isConcrete value.${name})
    else
      true;

  nodeOf =
    value:
    if isLattice value then
      value.__lattice__
    else if
      (value |> std.Attrs.containsKey "__tag__") && (value |> std.Attrs.containsKey "__value__")
    then
      {
        kind = "data";
        name = value.__tag__;
        inner = value.__value__;
      }
    else if builtins.isAttrs value && !isLeafAtom value then
      {
        kind = "attrs";
        fields = std.keysOf value |> std.Attrs.fromKeys (name: value.${name});
        optional = { };
        rest = neverNode;
      }
    else if builtins.isList value then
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

  isNeverNode = x: (nodeOf x).kind == "never";
  isAnyNode = x: (nodeOf x).kind == "any";
  isAnyFn = n: n.kind == "function" && isNeverNode n.input && isAnyNode n.output;

  describeScalar =
    value:
    if
      builtins.isInt value
      || builtins.isFloat value
      || builtins.isBool value
      || builtins.isString value
      || builtins.isNull value
    then
      builtins.toJSON value
    else if builtins.isPath value then
      toString value
    else if builtins.isFunction value then
      let
        args = builtins.functionArgs value;
      in
      if std.Attrs.isEmpty args then
        "<lambda>"
      else
        "<lambda { ${
          args
          |> std.Attrs.entries
          |> std.List.map ({ name, value }: "${name}${value |> std.Boolean.thenString "?"}")
          |> std.String.join ", "
        } }>"
    else if value |> hasAnd "__tag__" builtins.isString then
      value.__tag__
    else if std.isObject value then
      "<object>"
    else if isLeafAtom value then
      "<${value |> std.Attrs.get "type" |> std.Option.unwrapOr "atom"}${
        value |> std.Attrs.get "name" |> std.Option.mapOr "" (n: " ${n}")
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
            (node.elements |> std.List.map (e: e |> nodeOf |> describeNode))
            ++ (if !isNeverNode node.tail then [ "...${node.tail |> nodeOf |> describeNode}" ] else [ ]);
        in
        "[ ${parts |> std.String.join ", "} ]"
    else if node.kind == "attrs" then
      if
        std.Attrs.isEmpty node.fields && std.Attrs.isEmpty node.optional && !isNeverNode node.rest
      then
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
      node.items |> std.List.map (x: x |> nodeOf |> describeNode) |> std.String.join " & "
    else if node.kind == "or" then
      node.items |> std.List.map (x: x |> nodeOf |> describeNode) |> std.String.join " | "
    else
      "<type>";

  # Bound subsumption: does bound `a` imply bound `b` (`a ⊑ b`)?
  # Matches CUE `internal/core/subsume/value.go:bound` with discrete Int normalization.
  subBound =
    rawA: rawB:
    let
      a = normIntBound rawA;
      b = normIntBound rawB;
    in
    if valueKindOf a.value != valueKindOf b.value then
      false
    else if b.op == "gt" then
      (a.op == "gte" && b.value < a.value) || (a.op == "gt" && b.value <= a.value)
    else if b.op == "gte" then
      (a.op == "gt" || a.op == "gte") && b.value <= a.value
    else if b.op == "lt" then
      (a.op == "lte" && b.value > a.value) || (a.op == "lt" && b.value >= a.value)
    else if b.op == "lte" then
      (a.op == "lt" || a.op == "lte") && b.value >= a.value
    else if b.op == "ne" then
      (a.op == "ne" && a.value == b.value)
      || (a.op == "gte" && b.value < a.value)
      || (a.op == "gt" && b.value <= a.value)
      || (a.op == "lt" && b.value >= a.value)
      || (a.op == "lte" && b.value > a.value)
    else if b.op == "match" || b.op == "notMatch" then
      a.op == b.op && a.value == b.value
    else
      false;

  # Subsumption: `sub seen a b` checks `a ⊑ b` (a is more specific than / an instance of b).
  sub =
    seen: rawA: rawB:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
    in
    if b.kind == "any" || a.kind == "never" then
      true
    else if a.kind == "named" && b.kind == "named" then
      let
        pair = "${a.name}<=${b.name}";
      in
      a.name == b.name || (seen |> std.List.contains pair) || sub (seen ++ [ pair ]) a.inner b.inner
    else if a.kind == "or" then
      a.items |> std.List.all (item: sub seen item rawB)
    else if b.kind == "and" then
      b.items |> std.List.all (item: sub seen rawA item)
    else if b.kind == "never" then
      false
    else if b.kind == "or" then
      (b.items |> std.List.any (item: sub seen rawA item)) || (a.kind == "named" && sub seen a.inner rawB)
    else if a.kind == "and" then
      a.items |> std.List.any (item: sub seen item rawB)
    else if a.kind == "named" then
      sub seen a.inner rawB
    else if b.kind == "named" then
      sub seen rawA b.inner
    else if a.kind == "function" && b.kind == "function" then
      sub seen b.input a.input && sub seen a.output b.output
    else if isAnyFn b then
      isCallable rawA || (a.kind == "attrs" && (a.fields |> hasAnd "__functor" (f: sub seen f rawB)))
    else if b.kind == "scalar" then
      a.kind == "scalar" && sameScalar a.value b.value
    else if a.kind == "scalar" then
      if b.kind == "atom" then
        atomKindOf a.value |> std.Option.mapOr false (std.cmp.eq b.name)
      else if b.kind == "bound" then
        boundMatches b.op b.value a.value
      else if b.kind == "refine" then
        sub seen rawA b.super && b.pred a.value
      else
        false
    else if b.kind == "bound" && b.op == "ne" && isConcrete rawA then
      boundMatches "ne" b.value rawA
    else if a.kind == "atom" && b.kind == "atom" then
      a.name == b.name
    else if a.kind == "bound" && b.kind == "atom" then
      valueKindOf a.value == b.name
    else if
      a.kind == "bound"
      && a.op == "ne"
      && b.kind == "list"
      && std.List.isEmpty b.elements
      && isAnyNode b.tail
    then
      builtins.isList a.value
    else if
      a.kind == "bound"
      && a.op == "ne"
      && b.kind == "attrs"
      && std.Attrs.isEmpty b.fields
      && std.Attrs.isEmpty b.optional
      && isAnyNode b.rest
    then
      builtins.isAttrs a.value && !isLeafAtom a.value
    else if a.kind == "bound" && b.kind == "bound" then
      subBound a b
    else if a.kind == "refine" && b.kind == "refine" then
      a.name == b.name || sub seen a.super rawB
    else if a.kind == "refine" then
      sub seen a.super rawB
    else if b.kind == "refine" then
      isConcrete rawA && sub seen rawA b.super && b.pred rawA
    else if a.kind == "data" && b.kind == "data" then
      a.name == b.name && sub seen a.inner b.inner
    else if a.kind == "list" && b.kind == "list" then
      let
        lengthA = std.List.length a.elements;
        lengthB = std.List.length b.elements;
      in
      if lengthB > lengthA || (isNeverNode b.tail && lengthA > lengthB) then
        false
      else
        let
          prefixOk =
            std.List.generate (
              i: sub seen (builtins.elemAt a.elements i) (builtins.elemAt b.elements i)
            ) lengthB
            |> std.List.all std.Function.id;
          extraCount = lengthA - lengthB;
          extraOk =
            extraCount == 0
            || (
              std.List.generate (i: sub seen (builtins.elemAt a.elements (lengthB + i)) b.tail) extraCount
              |> std.List.all std.Function.id
            );
        in
        prefixOk && extraOk && sub seen a.tail b.tail
    else if a.kind == "attrs" && b.kind == "attrs" then
      let
        reqOk =
          b.fields
          |> std.Attrs.keys
          |> std.List.all (k: a.fields |> hasAnd k (v: sub seen v b.fields.${k}));
        optOk =
          b.optional
          |> std.Attrs.keys
          |> std.List.all (
            k:
            let
              target = b.optional.${k};
            in
            if a.fields |> std.Attrs.containsKey k then
              sub seen a.fields.${k} target
            else if a.optional |> std.Attrs.containsKey k then
              sub seen a.optional.${k} target
            else
              sub seen a.rest target
          );
        extraReqOk =
          a.fields
          |> std.Attrs.keys
          |> std.List.filter (
            k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
          )
          |> std.List.all (k: sub seen a.fields.${k} b.rest);
        extraOptOk =
          a.optional
          |> std.Attrs.keys
          |> std.List.filter (
            k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
          )
          |> std.List.all (k: sub seen a.optional.${k} b.rest);
      in
      reqOk && optOk && extraReqOk && extraOptOk && sub seen a.rest b.rest
    else
      false;

  # Unify two non-`or`, non-`and` lattice nodes.
  # Returns `Option Value`: `Some t` if simplified/unified to a single node (including Never),
  # `None` if both constraints are compatible and irreducible (stay in `and`).
  unifyPair =
    rawA: rawB:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
      # Simplify a pair of bounds during unification (CUE `internal/core/adt/simplify.go:SimplifyBounds`,
      # tightened for strict Int/Float/String separation).
      simplifyBoundPair =
        rawX: rawY:
        let
          x = normIntBound rawX;
          y = normIntBound rawY;
          isLower = op: op == "gt" || op == "gte";
          isUpper = op: op == "lt" || op == "lte";
          checkOpposite =
            lo: hi:
            if hi.value < lo.value then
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
            else if other.op == "ne" && builtins.isBool neBound.value && neBound.value != other.value then
              std.Option.Some neverNode
            else
              std.Option.None;
        in
        if valueKindOf x.value != valueKindOf y.value then
          std.Option.Some neverNode
        else if subBound rawX rawY then
          std.Option.Some (mkLattice rawX)
        else if subBound rawY rawX then
          std.Option.Some (mkLattice rawY)
        else if x.op == "ne" then
          tightenNe x y
        else if y.op == "ne" then
          tightenNe y x
        else if isLower x.op && isUpper y.op then
          checkOpposite x y
        else if isUpper x.op && isLower y.op then
          checkOpposite y x
        else
          std.Option.None;
      canBeCallable = kind: kind == "attrs" || kind == "data" || kind == "refine";
    in
    if a.kind == "never" || b.kind == "never" then
      std.Option.Some neverNode
    else if a.kind == "any" then
      std.Option.Some rawB
    else if b.kind == "any" then
      std.Option.Some rawA
    else if sub std.List.empty rawA rawB then
      std.Option.Some rawA
    else if sub std.List.empty rawB rawA then
      std.Option.Some rawB
    else if a.kind == "named" then
      std.Option.Some (meet a.inner rawB)
    else if b.kind == "named" then
      std.Option.Some (meet rawA b.inner)
    else if a.kind == "scalar" || b.kind == "scalar" then
      std.Option.Some neverNode
    else if a.kind == "bound" && b.kind == "bound" then
      simplifyBoundPair a b
    else if a.kind == "function" && b.kind == "function" then
      std.Option.Some (mkLattice {
        kind = "function";
        input = join a.input b.input;
        output = meet a.output b.output;
      })
    else if (isAnyFn a && canBeCallable b.kind) || (isAnyFn b && canBeCallable a.kind) then
      std.Option.None
    else if a.kind == "list" && b.kind == "list" then
      let
        lengthA = std.List.length a.elements;
        lengthB = std.List.length b.elements;
        maxLength = if lengthA > lengthB then lengthA else lengthB;
        elemAt =
          list: i: if i < std.List.length list.elements then builtins.elemAt list.elements i else list.tail;
        unifiedElems = std.List.generate (i: meet (elemAt a i) (elemAt b i)) maxLength;
      in
      if unifiedElems |> std.List.any isNeverNode then
        std.Option.Some neverNode
      else
        std.Option.Some (mkLattice {
          kind = "list";
          elements = unifiedElems;
          tail = meet a.tail b.tail;
        })
    else if a.kind == "attrs" && b.kind == "attrs" then
      let
        lookupIn =
          s: k:
          if s.fields |> std.Attrs.containsKey k then
            s.fields.${k}
          else if s.optional |> std.Attrs.containsKey k then
            s.optional.${k}
          else
            s.rest;
        reqKeys = (a.fields |> std.Attrs.keys) ++ (b.fields |> std.Attrs.keys) |> std.List.unique;
        unifiedFields = reqKeys |> std.Attrs.fromKeys (k: meet (lookupIn a k) (lookupIn b k));
        optKeys =
          (a.optional |> std.Attrs.keys) ++ (b.optional |> std.Attrs.keys)
          |> std.List.unique
          |> std.List.filter (k: !(unifiedFields |> std.Attrs.containsKey k));
        unifiedOptional =
          optKeys
          |> std.List.filterMap (
            k:
            let
              v = meet (lookupIn a k) (lookupIn b k);
            in
            (!isNeverNode v)
            |> std.Boolean.thenSome {
              name = k;
              value = v;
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
          rest = meet a.rest b.rest;
        })
    else if a.kind == "data" && b.kind == "data" then
      if a.name != b.name then
        std.Option.Some neverNode
      else
        let
          inner = meet a.inner b.inner;
        in
        if isNeverNode inner then
          std.Option.Some neverNode
        else
          std.Option.Some (mkLattice {
            kind = "data";
            inherit (a) name;
            inherit inner;
          })
    else if a.kind == "refine" || b.kind == "refine" then
      let
        superCheck =
          if a.kind == "refine" && b.kind == "refine" then
            meet a.super b.super
          else if a.kind == "refine" then
            meet a.super rawB
          else
            meet rawA b.super;
      in
      if isNeverNode superCheck then std.Option.Some neverNode else std.Option.None
    else
      std.Option.Some neverNode;

  # Join (`⊔`): `a | b`
  join =
    rawB: rawA:
    let
      flattenOr =
        x:
        let
          n = nodeOf x;
        in
        if n.kind == "or" then n.items |> std.List.flatMap flattenOr else [ x ];
      items = (flattenOr rawA ++ flattenOr rawB) |> std.List.filter (x: !isNeverNode x);
    in
    if std.List.isEmpty items then
      neverNode
    else if items |> std.List.any isAnyNode then
      anyNode
    else
      let
        # Drop any branch subsumed by another branch (`1 | Int => Int`).
        deduped =
          items
          |> std.List.fold std.List.empty (
            acc: x:
            if acc |> std.List.any (y: sub std.List.empty x y) then
              acc
            else
              (acc |> std.List.filter (y: !(sub std.List.empty y x))) ++ [ x ]
          );
      in
      if std.List.length deduped == 1 then
        builtins.head deduped
      else
        mkLattice {
          kind = "or";
          items = deduped;
        };

  # Meet / unification (`⊓`): `a & b`
  meet =
    rawB: rawA:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
      flattenAnd =
        x:
        let
          n = nodeOf x;
        in
        if n.kind == "and" then n.items |> std.List.flatMap flattenAnd else [ x ];
      insertConjunct =
        acc: x:
        let
          step =
            remaining: pending: kept:
            if std.List.isEmpty remaining then
              kept ++ [ pending ]
            else
              let
                h = std.List.head' remaining;
                t = std.List.tail' remaining;
              in
              unifyPair h pending
              |> std.Option.mapOr (step t pending (kept ++ [ h ])) (
                m: if isNeverNode m then [ neverNode ] else step t m kept
              );
        in
        if acc |> std.List.any isNeverNode then [ neverNode ] else step acc x std.List.empty;
    in
    if a.kind == "never" || b.kind == "never" then
      neverNode
    else if a.kind == "any" then
      rawB
    else if b.kind == "any" then
      rawA
    else if sub std.List.empty rawA rawB then
      rawA
    else if sub std.List.empty rawB rawA then
      rawB
    else if a.kind == "or" then
      a.items |> std.List.map (x: meet rawB x) |> std.List.fold neverNode (acc: x: acc |> join x)
    else if b.kind == "or" then
      b.items |> std.List.map (y: meet y rawA) |> std.List.fold neverNode (acc: x: acc |> join x)
    else
      let
        reduced = (flattenAnd rawA ++ flattenAnd rawB) |> std.List.fold std.List.empty insertConjunct;
      in
      if std.List.isEmpty reduced then
        anyNode
      else if reduced |> std.List.any isNeverNode then
        neverNode
      else if std.List.length reduced == 1 then
        builtins.head reduced
      else
        mkLattice {
          kind = "and";
          items = reduced;
        };

  unwrapNode =
    node: value:
    if node.kind == "data" then
      value.__value__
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

      Abstract nodes carry `{ __lattice__; }` (inherited via Self `value-` parents, tracked in `slots.dunder`), while concrete values sit directly in the lattice.
      Lattice ops: `top`, `bottom`, `lte` (`⊑`), `gte` (`⊒`), `eq` (`≡`), `meet` (`⊓`), `join` (`⊔`), `meetAll`, `joinAll`, `disjoint`, `isNever`, `isAny`, `isConcrete`, `isLattice`.
      Constructors: `Atom`, `Bound.{lt,lte,gt,gte,ne,match,notMatch}`, `Function`, `Attrs`, `List`, `Variant`, `Unit`, `Data`, `Refine`, `Named`, `Parameterized`.
      Transforms & validation: `open`, `close`, `Abstract`, `abstract`, `interfaceOf`, `implements`, `validate`, `formatError`, `check`, `check'`, `unwrap`, `unwrap'`, `describe`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        lattice- = (std.metadataOf std.Lattice).std.test.spec;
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
                __functor = self: x: x + self.a;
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
              addOne = std.Function.of std.Integer std.Integer (x: x + 1);
              badOutput = std.Function.of std.Integer std.Integer (x: toString x);
            in
            (
              (addOne 41) == 42
              && (addOne |> self.lte (std.Function std.Integer std.Integer))
              && (addOne |> self.lte (std.Function std.Integer std.Any))
              && (addOne |> self.lte std.Function)
              && (std.Function std.Any std.Integer |> self.lte (std.Function std.Integer std.Any))
              && !(std.Function std.Integer std.Any |> self.lte (std.Function std.Any std.Integer))
              && !(builtins.tryEval (addOne "nope")).success
              && !(builtins.tryEval (badOutput 1)).success
            )
            |> std.test.ok;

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
              (
                (Color.Gray 10 |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Gray 20
                && (Color.Rgb "abc" |> Color.mapCases { Rgb = std.String.toUpper; }) == Color.Rgb "ABC"
                && (Color.Transparent |> Color.mapCases { Gray = std.Integer.mul 2; }) == Color.Transparent
                &&
                  (Color.Gray 10 |> Color.traverseCases std.Option { Gray = x: std.Option.Some (x + 1); })
                  == std.Option.Some (Color.Gray 11)
                &&
                  (Color.Transparent |> Color.traverseCases std.Option { Gray = x: std.Option.Some (x + 1); })
                  == std.Option.Some Color.Transparent
                && !(builtins.tryEval (Color.Transparent |> Color.mapCases { Unknown = std.Function.id; })).success
              )
              |> std.test.ok;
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
                std.kernel.throwIf (!isOrderable value)
                  "Value.Bound.${op}: expected orderable Int, Float, or String, got ${
                    value |> nodeOf |> describeNode
                  }";
            mkRegex =
              op: value:
              mkLattice {
                kind = "bound";
                inherit op value;
              }
              |>
                std.kernel.throwIf (!builtins.isString value)
                  "Value.Bound.${op}: expected regex String, got ${value |> nodeOf |> describeNode}";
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
              |> std.kernel.throwIf (
                !isConcrete value || builtins.isFunction value
              ) "Value.Bound.ne: expected concrete non-function value, got ${value |> nodeOf |> describeNode}";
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
            |> std.Boolean.thenAttrs {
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

        Unit = name: { __tag__ = name; };

        Data =
          name: defaultValue:
          {
            __functor = _: value: {
              __tag__ = name;
              __value__ = value;
            };
          }
          // mkLattice {
            kind = "data";
            inherit name;
            inner = defaultValue;
          };

        Parameterized =
          let
            mapReturn = f: x: if builtins.isFunction x then arg: mapReturn f (x arg) else f x;
          in
          default: fn:
          (default fn)
          // {
            __functor = self: mapReturn (res: self // res) fn;
          };

        Attrs =
          {
            fields ? { },
            optional ? { },
            rest ? neverNode,
          }:
          mkLattice {
            kind = "attrs";
            fields = std.keysOf fields |> std.Attrs.fromKeys (name: fields.${name});
            optional = std.keysOf optional |> std.Attrs.fromKeys (name: optional.${name});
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
            n = nodeOf value;
          in
          if n.kind == "attrs" then
            mkLattice (n // { rest = if isNeverNode n.rest then anyNode else n.rest; })
          else if n.kind == "list" then
            mkLattice (n // { tail = if isNeverNode n.tail then anyNode else n.tail; })
          else
            value;

        close =
          value:
          let
            n = nodeOf value;
          in
          if n.kind == "attrs" then
            mkLattice (n // { rest = neverNode; })
          else if n.kind == "list" then
            mkLattice (n // { tail = neverNode; })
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
                  handlers
                  |> std.Attrs.keys
                  |> std.List.filter (name: !(cases |> std.Attrs.containsKey name));
                matched = names |> std.List.filter (name: sub std.List.empty value cases.${name});
                name = builtins.head matched;
              in
              if !std.List.isEmpty unknown then
                throw "Value.Variant.match: unknown variant handlers [${unknown |> std.String.join ", "}]"
              else if std.List.isEmpty matched then
                throw "Value.Variant.match: expected ${describeNode node}, got ${value |> nodeOf |> describeNode}"
              else if std.List.length matched > 1 then
                throw "Value.Variant.match: ambiguous match across [${matched |> std.String.join ", "}]"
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
                throw "Value.Variant.match: non-exhaustive handlers, missing [${missing |> std.String.join ", "}]"
              else
                dispatch (std.Function.const (throw "unreachable")) handlers value;

            matchOr = dispatch;

            mapCases =
              handlers:
              dispatch std.Function.id (
                handlers
                |> std.Attrs.mapWithKey (
                  name: f: x:
                  wrapCase name (f x)
                )
              );

            traverseCases =
              A: handlers:
              dispatch A.pure (
                handlers
                |> std.Attrs.mapWithKey (
                  name: f: x:
                  f x |> A.map (wrapCase name)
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
          iface:
          if std.isObject iface then
            let
              fields =
                (std.mirrorOf iface).slots.metadata
                |> std.Attrs.filterMap (
                  meta: (meta ? std.Value.requires) |> std.Boolean.thenSome meta.std.Value.requires
                );
            in
            self.Attrs {
              inherit fields;
              rest = anyNode;
            }
          else
            iface;

        implements =
          interface: object:
          let
            schema = self.interfaceOf interface;
            target =
              if std.isObject object then
                std.keysOf object |> std.Attrs.fromKeys (k: object.${k})
              else
                object;
            node = nodeOf schema;
            noAbstract =
              if node.kind == "attrs" then
                node.fields
                |> std.Attrs.keys
                |> std.List.all (
                  name: (target |> std.Attrs.containsKey name) && target.${name} != abstractUnit
                )
              else
                true;
          in
          noAbstract && sub std.List.empty target schema;

        isNever = isNeverNode;
        isAny = isAnyNode;
        disjoint = other: a: (a |> meet other) |> isNeverNode;
        inherit isConcrete isLattice;

        validate =
          let
            validateAt =
              path: super: value:
              let
                b = nodeOf super;
                a = nodeOf value;
                fail =
                  reason:
                  std.Result.Err {
                    inherit path reason;
                    expected = describeNode b;
                    got = describeNode a;
                  };
              in
              if sub std.List.empty value super then
                std.Result.Ok value
              else if b.kind == "named" then
                validateAt path b.inner value
              else if b.kind == "and" then
                b.items
                |> std.List.fold (std.Result.Ok value) (
                  acc: item: acc |> std.Result.flatMap (_: validateAt path item value)
                )
              else if b.kind == "data" && a.kind == "data" && a.name == b.name then
                validateAt (path ++ [ b.name ]) b.inner a.inner |> std.Result.map (std.Function.const value)
              else if b.kind == "list" && a.kind == "list" then
                let
                  lengthA = std.List.length a.elements;
                  lengthB = std.List.length b.elements;
                in
                if lengthB > lengthA then
                  fail "expected at least ${toString lengthB} elements, got ${toString lengthA}"
                else if isNeverNode b.tail && lengthA > lengthB then
                  fail "expected exactly ${toString lengthB} elements, got ${toString lengthA}"
                else
                  std.List.generate (
                    i:
                    let
                      expectedElem = if i < lengthB then builtins.elemAt b.elements i else b.tail;
                    in
                    validateAt (path ++ [ "[${toString i}]" ]) expectedElem (builtins.elemAt a.elements i)
                  ) lengthA
                  |> std.List.fold (std.Result.Ok value) (
                    acc: result: acc |> std.Result.flatMap (_: result |> std.Result.map (std.Function.const value))
                  )
              else if b.kind == "attrs" && a.kind == "attrs" then
                let
                  checkReq =
                    b.fields
                    |> std.Attrs.keys
                    |> std.List.fold (std.Result.Ok value) (
                      acc: k:
                      acc
                      |> std.Result.flatMap (
                        _:
                        if !(a.fields |> std.Attrs.containsKey k) then
                          std.Result.Err {
                            path = path ++ [ k ];
                            expected = b.fields.${k} |> nodeOf |> describeNode;
                            got = "<missing>";
                            reason = "missing required field '${k}'";
                          }
                        else
                          validateAt (path ++ [ k ]) b.fields.${k} a.fields.${k} |> std.Result.map (std.Function.const value)
                      )
                    );
                  checkOpt =
                    b.optional
                    |> std.Attrs.keys
                    |> std.List.fold checkReq (
                      acc: k:
                      acc
                      |> std.Result.flatMap (
                        _:
                        if a.fields |> std.Attrs.containsKey k then
                          validateAt (path ++ [ k ]) b.optional.${k} a.fields.${k}
                          |> std.Result.map (std.Function.const value)
                        else
                          std.Result.Ok value
                      )
                    );
                  checkExtra =
                    a.fields
                    |> std.Attrs.keys
                    |> std.List.filter (
                      k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
                    )
                    |> std.List.fold checkOpt (
                      acc: k:
                      acc
                      |> std.Result.flatMap (
                        _:
                        if isNeverNode b.rest then
                          std.Result.Err {
                            path = path ++ [ k ];
                            expected = "<disallowed>";
                            got = a.fields.${k} |> nodeOf |> describeNode;
                            reason = "unexpected field '${k}' in closed attrs";
                          }
                        else
                          validateAt (path ++ [ k ]) b.rest a.fields.${k} |> std.Result.map (std.Function.const value)
                      )
                    );
                in
                checkExtra
              else
                fail "value mismatch";
          in
          super: value: validateAt std.List.empty super value;

        inherit formatError;

        check = schema: value: sub std.List.empty value schema |> std.Boolean.thenSome value;

        check' =
          schema: value:
          if sub std.List.empty value schema then
            value
          else
            value
            |> self.validate schema
            |> std.Result.match {
              Ok = std.Function.id;
              Err = err: throw (formatError err);
            };

        unwrap =
          schema: value:
          sub std.List.empty value schema |> std.Boolean.thenSome (unwrapNode (nodeOf schema) value);

        unwrap' =
          schema: value:
          unwrapNode (nodeOf schema) value
          |> std.kernel.throwIf (!(sub std.List.empty value schema)) "expected ${self.describe schema}";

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
      __tag__ = "std.Unit";
    };
}
