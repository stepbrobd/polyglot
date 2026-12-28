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
      # a string after such a token would complete an include
    ) && (opaque == null || builtins.match opaque.stop (value + "\"") == null)
      || throw "Invalid spelling for token ${name}";
    value;

  # Native text must not leave its position, so its strings, comments and brackets are
  # complete. Outside brackets a comma, a separator or a block needs a rule that derives one.
  # The latter two end the text, unless it is a whole statement in a list, where others can
  # follow. A rule that always ends that way needs text that does.
  opaque = if lines then null else grammar.text or null;
  nesting = {
    "(" = 1;
    "[" = 1;
    "{" = 1;
    "[=" = 1;
    ")" = -1;
    "]" = -1;
    "}" = -1;
    "=]" = -1;
  };
  enclosed = whole: name: text:
    let
      # a string can follow, which would complete an open string or include
      pieces = builtins.split "(${opaque.string}|${opaque.comment}|${opaque.stop}|[][(){},;])" (text + "\"");
      last = length pieces - 2;
      state = builtins.foldl' step { depth = 0; ending = null; } (lib.take last pieces);
      refused = { depth = -1; ending = null; };
      step = { depth, ending }@state: part:
        let
          token = if isList part then builtins.head part else lib.trim part;
          ended = depth == 0 && !whole && (ending == ";" || ending == "}" && token != ";");
          deeper = depth + nesting.${token};
        in
        if depth < 0 || token == "" || isList part && builtins.match opaque.comment token != null then state
        else if ended then refused
        else if isString part || builtins.match opaque.string token != null then { inherit depth; ending = ""; }
        else if depth == 0 && derives ? ${token} && !derives.${token}.${name} then refused
        else if token == "," || token == ";" then if depth > 0 then state else { inherit depth; ending = token; }
        else if nesting ? ${token} && deeper >= 0 then { depth = deeper; ending = if deeper == 0 then token else ""; }
        else refused;
    in
    opaque != null && last > 0 && builtins.head (builtins.elemAt pieces last) == "\""
    && state.depth == 0 && state.ending != null && (state.ending == ";" || state.ending == "}" || unfinished.${name});
  # In a language of lines, native text holds complete statements. A brace that stands alone
  # opens or closes a block, and a backslash joins two lines. A block cannot come first, where
  # it could belong to the statement before the text.
  lines = grammar ? text.word;
  complete = text:
    let
      inherit (grammar.text) string comment stop word;
      joined = "\\\n";
      pieces = builtins.split "(${string}|${comment}|${word}|\\\\\n)" text;
      blank = part: isString part && builtins.match "[ \t\n]*" part != null;
      ignored = token: token == joined || builtins.match comment token != null;
      words = builtins.filter (token: !ignored token)
        (map builtins.head (builtins.filter isList pieces));
      nest = depth: token:
        if depth < 0 then depth
        else if token == "{" then depth + 1
        else if token == "}" then depth - 1
        else depth;
    in
    lib.all (part: isList part || blank part) pieces
    && length (builtins.split stop text) == 1
    && words != [ ] && !(builtins.elem (builtins.head words) [ "{" "{}" ])
    && builtins.foldl' nest 0 words == 0;
  # The same for a language where [terminator] or a block ends a statement and a line break only
  # separates words. A string ends its word, so another word cannot touch it.
  terminated = text:
    let
      inherit (grammar.text) string comment stop word terminator;
      pieces = builtins.split "(${string}|${comment}|${word}|${lib.escapeRegex terminator}|[{}])" text;
      refused = { depth = -1; begun = false; closed = false; };
      step = { depth, begun, closed }@state: part:
        let token = builtins.head part; in
        if depth < 0 then state
        else if isString part then
          if part == "" then state
          else if builtins.match "[ \t\r\n]*" part == null then refused
          else state // { closed = false; }
        else if token == terminator || token == "{" then
          if begun then { depth = if token == "{" then depth + 1 else depth; begun = false; closed = false; }
          else refused
        else if token == "}" then
          if begun then refused else { depth = depth - 1; begun = false; closed = false; }
        else if closed then refused
        else if builtins.match comment token != null then state
        else { inherit depth; begun = true; closed = builtins.match string token != null; };
    in
    length (builtins.split stop text) == 1
    && lib.any (part: isList part && builtins.match comment (builtins.head part) == null) pieces
    && builtins.foldl' step { depth = 0; begun = false; closed = false; } pieces
    == { depth = 0; begun = false; closed = false; };
  outside = text: builtins.filter isString (builtins.split "(${opaque.string}|${opaque.comment})" text);
  fixed = symbol: let token = tokens.${symbol} or null; in if isString token then token else "";
  # each rule with the symbols outside brackets
  bare = lib.mapAttrs
    (_: lib.concatMap (rule: (builtins.foldl'
      (state: symbol: {
        depth = state.depth + nesting.${fixed symbol} or 0;
        symbols = state.symbols ++ lib.optional (state.depth == 0) symbol;
      })
      { depth = 0; symbols = [ ]; }
      rule.symbols).symbols))
    grammar.rules;
  # symbols that a rule reaches through the given ones of each rule
  reaches = symbols: test: lib.mapAttrs
    (name: _: lib.any ({ key }: test key) (builtins.genericClosure {
      startSet = [{ key = name; }];
      operator = { key }: map (key: { inherit key; }) (symbols.${key} or [ ]);
    }))
    grammar.rules;
  derives = lib.genAttrs [ "{" "," ";" ] (token: reaches bare (key: tokens.${key} or null == token));
  nullable =
    let
      grow = known:
        let
          empty = symbol: tokens.${symbol} or null == "" || known ? ${symbol};
          next = lib.filterAttrs (_: lib.any (rule: lib.all empty rule.symbols)) grammar.rules;
        in
        if length (attrNames next) == length (attrNames known) then known else grow next;
    in
    grow { };
  # the rules that can end without a separator or a block. A final symbol can be empty
  final = lib.mapAttrs
    (_: lib.concatMap (rule:
      let
        symbols = builtins.filter (symbol: tokens.${symbol} or null != "") (lib.reverseList rule.symbols);
        empty = lib.lists.findFirstIndex (symbol: !(nullable ? ${symbol})) (length symbols) symbols;
      in
      lib.take (empty + 1) symbols))
    grammar.rules;
  unfinished = reaches final (key: tokens ? ${key} && !(builtins.elem tokens.${key} [ ";" "}" ]));

  # assign each child its position once, skipping fixed and silent tokens
  production = symbols:
    let
      step = state: symbol:
        let
          token = tokens.${symbol} or null;
          fixed = isString token;
          part = children: next:
            let value = builtins.elemAt children state.arity; in
            if grammar.rules ? ${symbol} then { word = ""; next = expand false symbol value next; }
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
  expand = whole: name: tree: next:
    if isString tree && opaque != null then
      assert rules ? ${name} || throw "Unknown grammar rule ${name}";
      assert enclosed whole name tree
        || throw "Native text for ${name} must be complete, without an include or anything after its end";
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
  steps = arg: tree: builtins.genericClosure {
    startSet = [{ key = 0; word = ""; next = expand (arg.whole or false) arg.start tree null; }];
    operator = item: lib.optional (item.next != null) (item.next // { key = item.key + 1; });
  };
  words = arg: tree: builtins.filter (step: step.word != "") (steps arg tree);
  render = arg: tree: lib.concatStringsSep " " (map (step: step.word) (words arg tree));
in
{
  inherit render;
  constructors = import ./constructors.nix {
    inherit lib grammar inputs;
    render = name:
      assert isString name || throw "Expected a grammar rule name";
      render { start = name; };
    check = symbol: value:
      if grammar.rules ? ${symbol} then expand false symbol value null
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
  lines =
    if !lines then null
    else lib.types.addCheck lib.types.str (if grammar.text ? terminator then terminated else complete) // {
      description = "native text with complete statements";
      descriptionClass = "noun";
    };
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
      builtins.addErrorContext "while checking `${lib.showOption loc}':" (builtins.seq (render arg tree) tree);
  };
}
