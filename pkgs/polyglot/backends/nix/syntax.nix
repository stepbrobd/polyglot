{ lib, grammar, inputs ? { } }:
let
  inherit (builtins) attrNames isAttrs isList isString length;
  inherit (grammar) tokens;

  validToken = token: isString token || (isAttrs token && (
    if attrNames token == [ "pattern" ] then isString token.pattern && builtins.match token.pattern "" == null
    else attrNames token == [ "choices" ] && isList token.choices && token.choices != [ ]
      && lib.all (s: isString s && s != "") token.choices && lib.allUnique token.choices
  ));
  lexeme = name: token: value:
    assert isString value && value != "" && (
      if token ? pattern then builtins.match token.pattern value != null
      else token ? choices && builtins.elem value token.choices
    ) || throw "Invalid spelling for token ${name}";
    value;

  # assign each child its position once, skipping fixed and silent tokens
  production = symbols:
    let
      step = state: symbol:
        let
          token = tokens.${symbol} or null;
          fixed = isString token;
          part = children: next:
            let value = builtins.elemAt children state.arity; in
            if grammar.rules ? ${symbol} then { inherit symbol; tree = value; word = ""; next = expand symbol value next; }
            else { word = if fixed then token else lexeme symbol token value; inherit fixed next; };
        in
        assert (tokens ? ${symbol}) != (grammar.rules ? ${symbol}) || throw "Invalid grammar symbol ${symbol}";
        {
          arity = state.arity + (if fixed then 0 else 1);
          parts = [ part ] ++ state.parts;
        };
    in
    builtins.foldl' step { arity = 0; parts = [ ]; } symbols;
  rules = lib.mapAttrs
    (name: alternatives:
      let
        entry = rule: lib.nameValuePair (rule.tag or (lib.concatStringsSep " " rule.symbols)) (production rule.symbols);
        tags = builtins.listToAttrs (map entry alternatives);
      in
      assert !(tags ? outPath || tags ? __toString) || throw "Reserved Nix production tag for ${name}";
      assert length (attrNames tags) == length alternatives || throw "Duplicate production tag for ${name}";
      tags)
    grammar.rules;
  expand = name: tree: next:
    let
      keys = attrNames tree;
      tag = builtins.head keys;
      children = tree.${tag};
      rule = rules.${name}.${tag};
    in
    assert isAttrs tree && length keys == 1 || throw "Expected one production tag for ${name}";
    assert rules ? ${name} || throw "Unknown grammar rule ${name}";
    assert rules.${name} ? ${tag} || throw "Unknown production '${tag}' for ${name}";
    assert isList children && length children == rule.arity
      || throw "Expected ${toString rule.arity} children for ${name} production '${tag}'";
    builtins.foldl' (rest: part: part children rest) next rule.parts;

  # a single pending suffix visits left-recursive lists without nesting Nix calls
  steps = name: tree: builtins.genericClosure {
    startSet = [{ key = 0; symbol = name; inherit tree; word = ""; next = expand name tree null; }];
    operator = item: lib.optional (item.next != null) (item.next // { key = item.key + 1; });
  };
  words = name: tree: builtins.filter (step: step.word != "") (steps name tree);
  render = name: tree:
    assert isString name || throw "Expected a grammar rule name";
    lib.concatStringsSep " " (map (step: step.word) (words name tree));
in
{
  inherit render;
  constructors = import ./constructors.nix {
    inherit lib grammar render inputs;
    check = symbol: value:
      if grammar.rules ? ${symbol} then expand symbol value null
      else lexeme symbol tokens.${symbol} value;
  };
  literals = builtins.listToAttrs (map (s: lib.nameValuePair s true)
    (builtins.filter isString (builtins.attrValues tokens)));
  reserved = lib.mapAttrs
    (id: alternatives:
      let
        word = p:
          let token = tokens.${builtins.head p.symbols} or null; in
          assert length p.symbols == 1 && isString token && token != ""
            || throw "Expected one fixed token per alternative in ${id}";
          lib.nameValuePair token true;
      in
      builtins.listToAttrs (map word alternatives))
    grammar.rules;
  subtrees = symbol: name: tree: map (s: s.tree)
    (builtins.filter (s: (s.symbol or null) == symbol) (steps name tree));
  fixed = name: tree: map (step: if step.fixed then step.word else null) (words name tree);
  valid = !(rules ? outPath || rules ? __toString) && lib.all validToken (builtins.attrValues tokens) && lib.all
    (name:
      let tags = rules.${name}; in
      !(tokens ? ${name}) && tags != { } &&
        lib.all (rule: builtins.seq rule.arity true) (builtins.attrValues tags))
    (attrNames rules);
  type = arg: lib.types.mkOptionType {
    name = "syntax-${arg.start}";
    description = "${arg.start} syntax tree";
    descriptionClass = "noun";
    check = isAttrs;
    merge = loc: defs:
      let tree = lib.mergeEqualOption loc defs; in
      builtins.seq (render arg.start tree) tree;
  };
}
