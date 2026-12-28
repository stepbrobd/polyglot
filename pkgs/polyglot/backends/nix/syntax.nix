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

  # native text stays inside its position when its strings and comments are complete and
  # its braces balance. A separator outside braces could end the enclosing declaration
  opaque = grammar.text or null;
  pieces = text: builtins.filter isList (builtins.split "(${opaque.skip}|${opaque.stop}|[{};])" text);
  enclosed = name: text:
    let
      step = depth: groups:
        let piece = builtins.head groups; in
        if depth < 0 then depth
        else if piece == "{" then depth + 1
        else if piece == "}" then depth - 1
        else if piece == ";" then if depth > 0 || separated.${name} then depth else -1
        else if builtins.match opaque.skip piece != null then depth
        else -1;
    in
    opaque != null && lib.trim text != "" && builtins.foldl' step 0 (pieces text) == 0;
  outside = text: builtins.filter isString (builtins.split "(${opaque.skip})" text);
  # each rule with the symbols outside braces
  bare = lib.mapAttrs
    (_: lib.concatMap (rule: (builtins.foldl'
      (state: symbol:
        let token = tokens.${symbol} or null; in
        if token == "{" then state // { depth = state.depth + 1; }
        else if token == "}" then state // { depth = state.depth - 1; }
        else if state.depth == 0 then state // { symbols = state.symbols ++ [ symbol ]; }
        else state)
      { depth = 0; symbols = [ ]; }
      rule.symbols).symbols))
    grammar.rules;
  separated = lib.mapAttrs
    (name: _: lib.any ({ key }: tokens.${key} or null == ";") (builtins.genericClosure {
      startSet = [{ key = name; }];
      operator = { key }: map (key: { inherit key; }) (bare.${key} or [ ]);
    }))
    grammar.rules;

  # assign each child its position once, skipping fixed and silent tokens
  production = symbols:
    let
      step = state: symbol:
        let
          token = tokens.${symbol} or null;
          fixed = isString token;
          part = children: next:
            let value = builtins.elemAt children state.arity; in
            if grammar.rules ? ${symbol} then { word = ""; next = expand symbol value next; }
            else { word = if fixed then token else lexeme symbol token value; symbol = if fixed then null else symbol; inherit next; };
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
    if isString tree && opaque != null then
      assert rules ? ${name} || throw "Unknown grammar rule ${name}";
      assert enclosed name tree
        || throw "Native text for ${name} must complete its strings, comments and braces, without an include or a separator that ends the declaration";
      { word = tree; symbol = name; inherit next; }
    else
      let
        keys = attrNames tree;
        tag = builtins.head keys;
        children = tree.${tag};
        rule = rules.${name}.${tag};
      in
      assert isAttrs tree && length keys == 1
        || throw "Expected one production tag${lib.optionalString (opaque != null) " or native text"} for ${name}";
      assert rules ? ${name} || throw "Unknown grammar rule ${name}";
      assert rules.${name} ? ${tag} || throw "Unknown production '${tag}' for ${name}";
      assert isList children && length children == rule.arity
        || throw "Expected ${toString rule.arity} children for ${name} production '${tag}'";
      builtins.foldl' (rest: part: part children rest) next rule.parts;

  # a single pending suffix visits left-recursive lists without nesting Nix calls
  steps = name: tree: builtins.genericClosure {
    startSet = [{ key = 0; word = ""; next = expand name tree null; }];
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
  # words in order, each with its symbol unless the grammar fixes the spelling
  lexemes = words;
  inherit outside rules;
  valid = !(rules ? outPath || rules ? __toString) && lib.all validToken (builtins.attrValues tokens) && lib.all
    (name:
      let tags = rules.${name}; in
      !(tokens ? ${name}) && tags != { } &&
        lib.all (rule: builtins.seq rule.arity true) (builtins.attrValues tags))
    (attrNames rules);
  type = arg: lib.types.mkOptionType {
    name = "syntax-${arg.start}";
    description = "${arg.start} syntax tree" + lib.optionalString (opaque != null) " or native text";
    descriptionClass = "noun";
    check = value: isAttrs value || opaque != null && isString value;
    merge = loc: defs:
      let tree = lib.mergeEqualOption loc defs; in
      builtins.seq (render arg.start tree) tree;
  };
}
