{ lib, schema, plan, scope ? schema.root, presentation ? { }, resolvers ? { }, service ? false }:
let
  inherit (lib) mkOption types;

  indexBy = key: f: entries: builtins.listToAttrs (map (x: lib.nameValuePair (key x) (f x)) entries);
  byName = indexBy (x: x.name);
  writeTag = form: lib.concatStringsSep "-" form.path;
  template = parts: slots:
    lib.concatMapStrings (p: if builtins.isString p then p else slots.${p.arg}) parts;
  validTemplate = names: parts:
    let
      slots = map (p: p.arg) (builtins.filter builtins.isAttrs parts);
      piece = p: builtins.isString p || (
        builtins.isAttrs p && builtins.attrNames p == [ "arg" ] && builtins.elem p.arg names
      );
    in
    builtins.isList parts && lib.all piece parts && lib.allUnique names
    && builtins.sort builtins.lessThan names == builtins.sort builtins.lessThan slots;

  resolver =
    if (schema.resolve or null) == null || scope != schema.root then null
    else resolvers.${schema.resolve} or (throw "Missing resolver for ${schema.resolve}");
  syntax =
    if (schema.grammar or null) == null then null
    else import ./syntax.nix { inherit lib; inherit (schema) grammar; inputs = applications.inputs or { }; };
  hasTrees = syntax != null && lib.any
    (forms: lib.any
      (form: lib.any (arg: arg.kind == "syntax") form.args)
      forms)
    (builtins.attrValues schema.scopes);
  applications =
    if presentation ? calls then presentation.calls { inherit lib schema spell; inherit (syntax.constructors) list; }
    else { };
  calls = applications.forms or { };
  names = schema.identifier or null;
  spelling = name:
    let
      matches = text: builtins.match names.pattern text != null;
      quoted = names.quote + name + names.quote;
    in
    if name == "" || (names ? quote && lib.hasInfix names.quote name) then null
    else if matches name then name
    else if names ? quote && matches quoted then quoted
    else null;
  spell = name:
    let text = spelling name; in
    if text == null then throw "Invalid identifier '${name}'" else text;
  identifier = types.addCheck types.str (name: spelling name != null);
  octet = "(0|[1-9][0-9]?|1[0-9][0-9]|2[0-4][0-9]|25[0-5])";
  ipv4 = lib.concatStringsSep "[.]" (lib.replicate 4 octet);
  # a trailing dotted IPv4 address occupies two of the eight groups
  ipv6 = s:
    let
      mixed = builtins.match "(.*:)(${ipv4})" s;
      parts = lib.splitString "::" (if mixed == null then s else builtins.head mixed + "0:0");
      fields = lib.concatMap (p: if p == "" then [ ] else lib.splitString ":" p) parts;
      size = builtins.length fields;
    in
    ((builtins.length parts == 1 && size == 8) || (builtins.length parts == 2 && size < 8))
    && lib.all (f: builtins.match "[0-9a-fA-F]{1,4}" f != null) fields;
  octets = s: map builtins.fromJSON (lib.splitString "." s);
  ipv6Words = address:
    let
      mixed = builtins.match "(.*:)(${ipv4})" address;
      tail = octets (builtins.elemAt mixed 1);
      pair = i: lib.toHexString (builtins.elemAt tail i * 256 + builtins.elemAt tail (i + 1));
      full = if mixed == null then address else builtins.head mixed + "${pair 0}:${pair 2}";
    in
    map lib.fromHexString (lib.splitString ":" (lib.network.ipv6.fromString full).address);
  # count host bits in each word, including mixed IPv6 literals
  aligned = address: prefix:
    let
      v6 = lib.hasInfix ":" address;
      width = if v6 then 16 else 8;
      words = if v6 then ipv6Words address else octets address;
      check = i: value:
        let
          bits = lib.min width (lib.max 0 ((i + 1) * width - prefix));
          mask = lib.foldl' (n: _: 2 * n + 1) 0 (lib.replicate bits null);
        in
        builtins.bitAnd value mask == 0;
    in
    prefix <= (if v6 then 128 else 32) && lib.all lib.id (lib.imap0 check words);
  ip = arg: s:
    let
      pieces = lib.splitString "/" s;
      zones = lib.splitString "%" (builtins.head pieces);
      address = builtins.head zones;
      zone = lib.last zones;
      named = builtins.match "[a-zA-Z_.][a-zA-Z0-9._-]*" zone != null;
      length = lib.last pieces;
      v4 =
        if (arg.prefix or "") == "compact" && builtins.length pieces == 2
        then "${octet}([.]${octet}){0,3}"
        else ipv4;
      v6 = lib.hasInfix ":" address;
    in
    (!(arg ? family) || arg.family == (if v6 then 6 else 4))
    && (if v6 then ipv6 address else builtins.match v4 address != null)
    && (builtins.length zones == 1 || (
      arg.zone or false && v6 && builtins.length zones == 2 && builtins.stringLength (builtins.head pieces) <= 127
      && (if named then builtins.match "[fF][eE][89aAbB][0-9a-fA-F]:.*" address != null
      else builtins.match "0|[1-9][0-9]{0,9}" zone != null && builtins.fromJSON zone <= 4294967295)
    ))
    && (builtins.length pieces == 1 || (
      (arg ? prefix) && builtins.length pieces == 2 && builtins.match "(0|[1-9][0-9]{0,2})" length != null
      && aligned address (builtins.fromJSON length)
    ));
  integer = arg: types.oneOf (map
    (r: types.ints.between (builtins.head r) (builtins.elemAt r 1))
    arg.ranges);
  # hosts write numbers as text
  number = types.coercedTo types.int toString;
  # The arguments of one statement. A statement that cannot be repeated takes one argument
  # without a list. Definitions join only if the host adds the arguments of a second one
  arguments = { min ? 0, max ? null }: { single ? false, additive ? false, ... }: entry:
    let
      list = types.listOf entry;
      size =
        if max == null then "at least ${toString min}"
        else if min == max then toString min
        else "${toString min} to ${toString max}";
      bounded = types.addCheck list
        (xs: builtins.length xs >= min && (max == null || builtins.length xs <= max)) // {
        description = "list of ${size} arguments";
        descriptionClass = "noun";
      } // lib.optionalAttrs (!additive) {
        merge = loc: defs: lib.mergeEqualOption loc (map (def: def // { value = list.merge loc [ def ]; }) defs);
      };
    in
    if single && min <= 1
    then types.coercedTo entry lib.singleton bounded // { description = "argument or ${bounded.description}"; }
    else bounded;
  canQuote = x: builtins.match "([^\\\\]|\\\\[^\"])*" x != null;
  kinds = visited: {
    identifier = arg: types.addCheck identifier (name:
      (!(arg ? length) || builtins.stringLength name <= arg.length.max)
        && (!(arg ? except) || !(syntax.reserved.${arg.except} ? ${name})));
    symbol = _: identifier;
    boolean = _: types.bool;
    inherit integer;
    quoted = arg:
      let
        minimum = arg.length.min or 0;
        valid = s:
          let n = builtins.stringLength s; in
          n >= minimum && n <= arg.length.max &&
            builtins.match "[^\"\n\r]*" s != null &&
            lib.all (c: !lib.hasInfix c s) (lib.stringToCharacters (arg.forbid or ""));
      in
      types.addCheck types.str valid // {
        description = "single-line string of ${toString minimum} to ${toString arg.length.max} bytes without double quotes"
          + lib.optionalString (arg ? forbid) " or characters in ${builtins.toJSON arg.forbid}";
      };
    enum = arg: types.enum arg.tokens;
    lexeme = arg:
      let
        token = types.strMatching arg.pattern // lib.optionalAttrs (builtins.stringLength arg.pattern > 80) {
          description = "string with the spelling of one token";
        };
      in
      if builtins.match arg.pattern "0" == null then token else number token // { inherit (token) description; };
    text = _: number types.str // { description = "string"; };
    escaped = arg: types.addCheck types.str (x: canQuote x || (arg ? bare && builtins.match arg.bare x != null));
    braced = _: types.addCheck types.str (s:
      let
        # only count unescaped braces, even inside quotes
        step = depth: part:
          if depth < 0 || builtins.isString part then depth
          else
            let token = builtins.head part; in
            if token == "{" then depth + 1
            else if token == "}" then depth - 1
            else if token == "\\" then -1
            else depth;
      in
      builtins.foldl' step 0 (builtins.split "(\\\\.|[{}\\\\])" s) == 0);
    word = _: types.strMatching "[a-zA-Z0-9._-]+";
    ip = arg: types.addCheck types.str (ip arg) // {
      description = (if arg ? family then "IPv${toString arg.family}" else "IPv4 or IPv6") + " address"
        + lib.optionalString (arg.zone or false) " with optional numeric zone or link-local interface name"
        + lib.optionalString (arg ? prefix) " with optional prefix length"
        + lib.optionalString ((arg.prefix or "") == "compact") " (IPv4 allows omitted trailing zero octets before /)";
    };
    variant = arg: variantType visited arg.scope;
    series = arg:
      let
        entry = variantType visited arg.scope;
        list = types.listOf (
          if arg.text or false then types.either syntax.lines entry // { inherit (entry) getSubOptions; }
          else entry
        );
      in
      if arg ? length then arguments arg.length arg entry else list;
    block = arg: scopes.${arg.scope}.type;
  } // lib.optionalAttrs (syntax != null) { syntax = syntax.type; };
  constant = types.attrTag {
    symbol = mkOption {
      type = identifier;
      description = "Name of a constant.";
    };
  };
  argType = visited: arg:
    let
      value = (kinds visited).${arg.kind} arg;
      base = if arg.symbol or false then types.either value constant else value;
    in
    if arg ? alternatives
    then types.either base (types.enum arg.alternatives) // { inherit (base) getSubOptions; }
    else base;
  # a single possible constructor needs no tag in the public value
  only = id:
    let forms = scopes.${id}.forms; in
    if builtins.length forms == 1 then builtins.head forms else null;

  # cut documentation at a recursive edge while checking each finite value
  variantType = visited: id:
    if builtins.elem id visited then
      types.mkOptionType
        {
          name = "variant-${id}";
          description = "another ${id} choice";
          check = v: (variantType [ ] id).check v;
          merge = loc: defs: (variantType [ ] id).merge loc defs;
        }
    else
      let
        tag = form: mkOption {
          type = payloadType (visited ++ [ id ]) form;
          inherit (formOption form) description;
        };
      in
      if only id == null then types.attrTag (byName tag scopes.${id}.forms)
      else payloadType (visited ++ [ id ]) (only id);

  payloadFields = form: {
    inline = lib.findFirst (arg: arg.name == form.inline) null form.args;
    args = builtins.filter (arg: arg.name != form.identity && arg.name != form.inline) form.args;
  };
  # the enclosing block documents the same settings
  recursive = form: lib.any (arg: arg.kind == "block" && form.id == "${arg.scope}.${form.name}") form.args;
  # true writes such a statement without its only operand
  bare = form: lib.any (arg: arg.name == form.inline && arg ? optional) form.args;
  # settings of one scope can compare their priorities
  submodule = declare: types.submodule ({ options, ... }: { options = declare options; });
  payloadType = visited: form:
    let
      fieldType = argType visited;
      inherit (payloadFields form) inline args;
      option = arg: mkOption ({
        type = if arg ? optional then types.nullOr (fieldType arg) else fieldType arg;
        description = "Argument `${arg.name}` of ${cite form}" + contents [ ] arg;
      } // (if arg ? optional then { default = null; } else { }));
      children = if inline == null then _: { } else scopes.${inline.scope}.options;
      type =
        if form.args == [ ] then types.enum [ true ]
        else if bare form then types.either (types.enum [ true ]) (fieldType inline)
        else if inline != null && args == [ ] then fieldType inline
        else submodule (evaluated: byName option args // children evaluated);
    in
    # the module system would rebuild a type with submodules, together with its options
    if recursive form then type // { getSubOptions = _: { }; getSubModules = null; } else type;

  # the argument is a complete statement in a list, which others can follow
  lists = lib.concatMap (form: map (arg: arg.scope) (builtins.filter (arg: arg.kind == "series") form.args))
    (lib.concatLists (builtins.attrValues schema.scopes));
  statement = scope: form:
    builtins.length form.args == 1 && !(builtins.isString (builtins.head form.emit))
    && (form.cardinality == "many" || builtins.elem scope lists);

  # each decision belongs to a known form and cannot override its semantics
  definitions = lib.mapAttrs
    (scope: forms:
      let
        layout = plan.${scope};
        decisions = layout.fields;
        bind = form:
          let
            field = decisions.${form.name};
            known = keys: set: builtins.isAttrs set && lib.all
              (key: builtins.elem key keys && set.${key} != null)
              (builtins.attrNames set);
          in
          assert known [ "name" "cardinality" "args" "emit" "origins" "identity" "assigns" "docs" "review" ] form
            || throw "Invalid schema form ${scope}.${form.name}";
          assert known [ "path" "inline" "sequence" "notice" ] field
            || throw "Unknown Nix decision for ${scope}.${form.name}";
          {
            identity = null;
            inline = null;
            path = [ form.name ];
          } // form // field // {
            id = "${scope}.${form.name}";
            args =
              if statement scope form then map (arg: arg // { whole = true; }) form.args
              else if builtins.elem scope lists || form.cardinality == "many" && !(field ? sequence) then form.args
              else map (arg: if arg.name == field.inline or null then arg // { single = true; } else arg) form.args;
          };
      in
      assert layout ? fields && builtins.isAttrs decisions
        && lib.all (k: builtins.elem k [ "fields" "order" ]) (builtins.attrNames layout)
        && builtins.sort builtins.lessThan (map (f: f.name) forms) == builtins.attrNames decisions
        || throw "Nix plan disagrees with scope ${scope}";
      map bind forms)
    schema.scopes;

  # reject unsupported operations even when the user omits the corresponding setting
  validVariant = form:
    form.path == [ form.name ] && form.identity == null
    && form.cardinality == "optional" && !(form ? sequence) && !(form ? assigns);
  validAlternatives = arg:
    let
      tokens = arg.alternatives;
      allowed = t: builtins.isString t && (t == "*" || builtins.match "[a-zA-Z0-9_.-]+" t != null);
      overlaps = t:
        if arg.kind == "boolean" then t == arg.yes || t == arg.no
        else if arg.kind == "lexeme" then builtins.match arg.pattern t != null
        else if arg.kind == "ip" then ip arg t
        else if arg.kind == "integer" then
          builtins.match "0|-?[1-9][0-9]{0,18}" t != null && (integer arg).check (builtins.fromJSON t)
        else false;
    in
    !(arg ? alternatives) || (
      builtins.elem arg.kind [ "boolean" "ip" "integer" "lexeme" "syntax" "variant" ]
      && builtins.isList tokens && tokens != [ ] && lib.allUnique tokens
      && lib.all (t: allowed t && !overlaps t) tokens
    );
  supported = form:
    builtins.elem form.cardinality [ "optional" "many" ]
    && (!(calls ? ${form.id}) || (form.identity != null && form.inline == null))
    && lib.all (arg: documentKey arg.name && (arg.name != "__functor" || !(calls ? ${form.id}))) form.args
    && lib.all
      (arg: arg.kind != "ip" || (
        (!(arg ? family) || builtins.isInt arg.family && builtins.elem arg.family [ 4 6 ])
        && builtins.isBool (arg.zone or false)
        && (!(arg ? prefix) || builtins.elem arg.prefix [ "full" "compact" ] && (arg.prefix != "compact" || (arg.family or null) != 6))
        && (!(arg.zone or false) || (arg.family or null) != 4)
      ))
      form.args
    && lib.all (arg: (kinds [ ]) ? ${arg.kind} && (!builtins.elem arg.kind [ "block" "variant" "series" ] || schema.scopes ? ${arg.scope})) form.args
    && lib.all validAlternatives form.args
    && (names != null || lib.all (arg: !(arg.symbol or false || builtins.elem arg.kind [ "identifier" "symbol" ])) form.args)
    && lib.all (arg: !(arg ? symbol) || arg.symbol == true && builtins.elem arg.kind [ "integer" "quoted" ]) form.args
    && lib.all
      (arg: arg.kind != "identifier" || (
        (!(arg ? length) || (builtins.attrNames arg.length == [ "max" ] && builtins.isInt arg.length.max && arg.length.max > 0))
        && (!(arg ? except) || (syntax != null && builtins.isString arg.except && syntax ? reserved.${arg.except} && syntax.reserved.${arg.except} != { }))
      ))
      form.args
    && lib.all (arg: !(arg ? text) || (arg.kind == "series" && arg.text == true && syntax != null && syntax.lines != null)) form.args
    && lib.all (arg: arg.kind != "syntax" || (builtins.isString (arg.start or null) && schema.grammar.rules ? ${arg.start})) form.args
    && lib.all
      (arg: !builtins.elem arg.kind [ "variant" "series" ] || (
        let variants = definitions.${arg.scope}; in variants != [ ] && lib.all validVariant variants
        && (!(arg ? alternatives || arg ? text) || builtins.length variants != 1 || (builtins.head variants).inline == null
        || arg ? text && (payloadFields (builtins.head variants)).inline.kind == "series")
      ))
      form.args
    && lib.all
      (arg: !(arg ? optional) || (
        builtins.isAttrs arg.optional
        && lib.all (key: builtins.elem key [ "prefix" "suffix" ] && builtins.isString arg.optional.${key})
          (builtins.attrNames arg.optional)
        && arg.kind != "block"
        && arg.name != (form.identity or null)
      ))
      form.args
    && validTemplate (map (arg: arg.name) form.args) form.emit
    || throw "Polyglot cannot interpret form ${form.id}";
  optionKey = key: !builtins.elem key [ "_module" "_type" ];
  documentKey = key: optionKey key && !builtins.elem key [ "outPath" "__toString" ];

  source = o:
    "${o.path}:${toString o.line}"
    + lib.optionalString ((o.column or null) != null) ":${toString o.column}"
    + lib.optionalString (o.line != (o.last or o.line)) "-${toString o.last}";
  repeated = form: form.cardinality == "many" && !(form ? sequence);
  switch = form: (form.args == [ ] || bare form) && form.identity == null && !repeated form;
  # the schema lists the other evidence
  cite = form:
    let
      grammar = builtins.head form.origins;
      base = schema.source.url or null;
      links = lib.optional (form ? docs && form.docs ? anchor) "[Manual](${form.docs.anchor})"
        ++ lib.optional (base != null) "[Declaration](${base}/${grammar.path}#L${toString grammar.line})";
    in
    "`${form.id}` from `${source grammar}`."
    + lib.optionalString (links != [ ]) ("\n\n" + lib.concatStringsSep " | " links);
  describe = form:
    lib.optionalString (form ? notice) "**${form.notice}**\n\n"
    + lib.optionalString (recursive form) "This block takes the settings of the block that contains it.\n\n"
    + lib.optionalString (form ? docs && (form.docs.relation or "direct") == "direct") "${form.docs.text}\n\n"
    + lib.optionalString (form ? review) "${form.review}\n\n"
    + cite form;
  contents = seen: arg:
    if arg != null && arg.kind == "syntax" then
      "\n\nUse a `${arg.start}` syntax tree${lib.optionalString (schema.grammar ? text) " or native text, which can also replace a nonterminal in a tree if its brackets balance. The host parses the text when it checks the configuration"}. Each node maps one production tag to its children in order. Supply strings for variable tokens and trees for nonterminals. Omit fixed tokens.\n\nSee `syntax.rules.${arg.start}` for child types and `syntax.build.${arg.start}` for constructors. `syntax.list` builds regular sequences.${lib.optionalString (schema.grammar ? signatures) " `syntax.signatures` has the types that the host states for operands and results, which Polyglot does not check."} Group expressions explicitly. The renderer preserves tokens and never inserts parentheses."
    else
      lib.optionalString (arg != null && arg ? text) "\n\nAn entry can also be native text with complete statements, which only the host checks."
      + lib.optionalString
        (arg != null && builtins.elem arg.kind [ "variant" "series" ] && only arg.scope != null && !(builtins.elem arg.scope seen))
        (let form = only arg.scope; in "\n\n" + describe form + contents (seen ++ [ arg.scope ]) (payloadFields form).inline);
  formOption = form:
    let
      payload = payloadType [ ] form;
      copied = types.addCheck types.raw (v: builtins.isAttrs v && builtins.isFunction (v.__functor or null));
      item = if calls ? ${form.id} then types.coercedTo copied (v: removeAttrs v [ "__functor" ]) payload else payload;
      field =
        if repeated form then types.listOf item
        else if form.args == [ ] then types.bool
        else if bare form then types.either types.bool (argType [ ] (payloadFields form).inline)
        else item;
      keyed = form.identity != null;
      key = lib.findFirst (arg: arg.name == form.identity) null form.args;
    in
    mkOption ({
      type = if keyed then types.attrsOf item else types.nullOr field;
      default = if keyed then { } else null;
      description = describe form + contents [ ] (payloadFields form).inline
        + lib.optionalString (bare form) "\n\nTrue writes the statement without a value."
        + lib.optionalString (switch form) "\n\nFalse leaves the statement out. It does not undo an inherited setting."
        + lib.optionalString (calls ? ${form.id}) ("\n\n" + calls.${form.id}.description);
    } // lib.optionalAttrs keyed {
      apply = instances:
        let
          names = builtins.attrNames instances;
          invalid = lib.findFirst (n: !(argType [ ] key).check n) null names;
        in
        assert invalid == null || throw ("Invalid ${form.id} name '${invalid}'"
          + lib.optionalString (form ? review) "\n${form.review}");
        assert form.cardinality == "many" || builtins.length names <= 1
          || throw "Polyglot expected at most one ${form.id}";
        if calls ? ${form.id} then
          lib.mapAttrs (name: body: body // { __functor = calls.${form.id}.apply name; }) instances
        else instances;
    });

  lowerChoice = id: entry:
    if only id != null then lower (only id) null entry
    else
      let name = builtins.head (builtins.attrNames entry); in
      lower scopes.${id}.tags.${name} null entry.${name};
  projectArg = block: choice: arg: value:
    if builtins.elem value (arg.alternatives or [ ]) then value
    else if arg.kind == "block" then block scopes.${arg.scope} value
    else if arg.kind == "variant" then choice arg.scope value
    else if arg.kind == "series" then
      map (entry: if arg.text or false && builtins.isString entry then entry else choice arg.scope entry) value
    else value;
  lowerArg = arg: value:
    projectArg (scope: scope.lower) lowerChoice arg value;
  declaredArg = projectArg (scope: scope.declared)
    (id:
      if only id != null then declaredPayload (only id)
      else lib.mapAttrs (name: declaredPayload scopes.${id}.tags.${name}));
  omitted = form: value: bare form && value == true;
  declaredPayload = form: value:
    let
      inherit (payloadFields form) inline args;
      present = builtins.filter (arg: value.${arg.name} != null) args;
      headers = byName (arg: declaredArg arg value.${arg.name}) present;
      body = if omitted form value then value else declaredArg inline value;
    in
    builtins.seq value (if form.args == [ ] then value else if inline == null then headers else if args == [ ] then body else headers // body);
  lower = form: identity: value:
    let
      get = arg:
        if arg.name == form.identity then identity
        else if arg.name == form.inline then if omitted form value then null else value
        else value.${arg.name};
      present = arg: !(arg ? optional) || get arg != null;
    in
    # force the submodule check even for an empty or identity-only payload
    builtins.seq value {
      form = form.id;
      args = byName (arg: lowerArg arg (get arg)) (builtins.filter present form.args);
    };

  emitScalar = arg: value:
    if arg ? alternatives && builtins.elem value arg.alternatives then value
    else if arg.symbol or false && builtins.isAttrs value then spell value.symbol
    else if arg.kind == "boolean" then (if value then arg.yes else arg.no)
      # force a network parse even if the interface name cannot be resolved
    else if arg.kind == "ip" && arg ? prefix && builtins.match ".*%[a-zA-Z_.][^/]*" value != null then "${value}/128"
    else if arg.kind == "syntax" then syntax.render arg value
    else if arg.kind == "variant" then emit value
    else if arg.kind == "series" then
      lib.concatMapStringsSep arg.separator
        (entry: (if builtins.isString entry then entry else emit entry) + arg.terminator)
        value
    else if arg.kind == "block" then emitItems value
    else if arg.kind == "identifier" || arg.kind == "symbol" then spell value
    else if arg.kind == "braced" then "{${value}}"
    else if arg.kind == "escaped" then if !canQuote value then value else "\"" + builtins.replaceStrings [ "\"" ] [ "\\\"" ] value + "\""
    else if arg.kind == "quoted" then "\"${value}\""
    else if arg.kind == "text" then
      if builtins.match arg.bare value != null then value
      else "\"" + builtins.replaceStrings [ "\\" "\"" ] [ "\\\\" "\\\"" ] value + "\""
    else toString value;
  emit = item:
    let
      form = byId.${item.form};
      inherit (item) args;
      slot = arg:
        if args ? ${arg.name} then
          (arg.optional.prefix or "") + emitScalar arg args.${arg.name} + (arg.optional.suffix or "")
        else "";
    in
    # a constant can come from a file outside the store
    lib.warnIf (service && form ? notice && !lib.any (value: value ? symbol) (builtins.attrValues args)) "${form.id} ${form.notice}" (template form.emit (byName slot form.args));
  emitItems = lib.concatMapStringsSep "\n" emit;

  # A prefix collision would silently merge an option with its descendants.
  checkScope = id: fields:
    let
      layout = plan.${id};
      ordering = lib.optional (layout ? order) [ layout.order ];
      validPath = path: builtins.isList path && path != [ ] && lib.all (s: builtins.isString s && s != "" && optionKey s) path;
      valid = f:
        let
          payload = builtins.filter (arg: arg.name != f.identity) f.args;
          inline = lib.findFirst (arg: arg.name == f.inline) null payload;
          headers = map (arg: arg.name) (builtins.filter (arg: arg.name != f.inline) payload);
          distinct = child:
            !builtins.elem (builtins.head child.path) headers && !builtins.elem (child.sequence or null) headers;
        in
        supported f && validPath f.path
        && (f.identity == null || lib.any (arg: arg.name == f.identity && builtins.elem arg.kind [ "identifier" "word" "lexeme" "escaped" "text" ]) f.args)
        && (!(f ? notice) || builtins.isString f.notice)
        && (!(f ? assigns) || f.identity == null)
        && (!(f ? sequence) || (validPath [ f.sequence ] && f.cardinality == "many" && f ? assigns && f.identity == null))
        && (f.inline == null || (inline != null && (!(inline ? optional) || headers == [ ] && inline.kind != "boolean") && (
          headers == [ ] || (inline.kind == "block" && !(builtins.elem (plan.${inline.scope}.order or null) headers) && lib.all distinct definitions.${inline.scope})
        )));
      ordered = builtins.filter (f: f ? assigns && f ? sequence) fields;
      groups = lib.groupBy (f: f.assigns) ordered;
      sequences = lib.unique (lib.concatMap (p: lib.optional (p ? sequence) [ p.sequence ]) fields);
      paths = builtins.sort builtins.lessThan (map (p: p.path) fields ++ sequences ++ ordering);
      separate = prev: path: lib.take (builtins.length prev) path != prev;
    in
    lib.all valid fields
    && lib.all validPath ordering
    && lib.allUnique (map (f: [ f.sequence (writeTag f) ]) ordered)
    && lib.all (xs: lib.all (f: f.sequence == (builtins.head xs).sequence) xs) (builtins.attrValues groups)
    && (paths == [ ] || lib.all lib.id (lib.zipListsWith separate paths (builtins.tail paths)));

  # listed items exchange places. The last mention of a selector covers its remaining occurrences
  arrange = id: absent: requested: items:
    let
      selectorFor = item:
        if item ? sequence then item.sequence
        else if item.name == null then lib.concatStringsSep "." item.form.path
        else lib.setAttrByPath item.form.path item.name;
      rows = lib.imap0 (index: item: { inherit index item; }) items;
      available = lib.groupBy (row: builtins.toJSON (selectorFor row.item)) rows;
      mentions = lib.groupBy (mention: mention.key)
        (lib.imap0 (index: selector: { inherit index selector; key = builtins.toJSON selector; }) requested);
      place = key: group:
        let
          found = available.${key} or [ ];
          # an order can mention a spelling that another definition replaced or turned off
          picked = if builtins.elem key absent then lib.take (builtins.length found) group else group;
          last = builtins.length picked - 1;
        in
        # an attribute set with outPath has the key of a string
        assert last < builtins.length found
          && lib.all (mention: mention.selector == selectorFor (builtins.head found).item) picked
          || throw "Unknown or exhausted order selector ${key} in ${id}";
        lib.imap0
          (n: { index, ... }: { inherit index; rows = if n == last then lib.drop n found else [ (builtins.elemAt found n) ]; })
          picked;
      listed = lib.concatMap (pick: pick.rows)
        (lib.sortOn (pick: pick.index) (lib.concatLists (lib.mapAttrsToList place mentions)));
      slots = builtins.sort builtins.lessThan (map (row: row.index) listed);
      moved = builtins.listToAttrs (lib.zipListsWith (slot: row: lib.nameValuePair (toString slot) row.item) slots listed);
    in
    # check every selector, even in an empty scope
    builtins.seq (builtins.length listed)
      (map (row: let place = toString row.index; in (moved.${place} or row.item) // { listed = moved ? ${place}; }) rows);

  # lower once after module merging
  makeScope = id: forms:
    let
      key = plan.${id}.order or null;
      ordering = lib.optionalAttrs (key != null) {
        ${key} = mkOption {
          type = types.nullOr (types.listOf (types.either types.str (types.attrsOf types.raw)));
          default = null;
          description = ''
            Optional declaration order. The listed declarations exchange places in the given order and the others keep their default places. List option paths, or a nested attribute set mapping the option path to its name for a named declaration. Use the sequence name for ordered writes. The last mention of a path covers its remaining occurrences, which keep their list order.
          '';
        };
      };
      groups = lib.groupBy (f: f.sequence) (builtins.filter (f: f ? sequence) forms);
      tags = lib.mapAttrs (_: indexBy writeTag lib.id) groups;
      ordered = name: entry:
        let tag = builtins.head (builtins.attrNames entry); in
        { form = tags.${name}.${tag}; value = entry.${tag}; };
      writes = builtins.filter (f: f ? assigns) forms;
      named = lib.groupBy (f: f.assigns) writes;
      sequence = group: mkOption {
        type = types.nullOr (types.listOf (types.attrTag (indexBy writeTag
          (f: mkOption {
            type = payloadType [ ] f;
            inherit (formOption f) description;
          })
          group)));
        default = null;
        description = "Explicitly ordered writes. List them in the order when mixing them with named settings for the same destination.";
      };
      # the paths of every spelling of a destination
      spellings = lib.mapAttrs
        (_: group: map (f: f.path) group ++ lib.unique (map (f: [ f.sequence ]) (builtins.filter (f: f ? sequence) group)))
        named;
      # false leaves out a statement that needs no operand
      switches = map (form: form.path) (builtins.filter switch forms);
      unset = path: value: value == null || value == false && builtins.elem path switches;
      writesTo = dest: path: value:
        !(unset path value) && (!isSequence path || lib.any (entry: (ordered (builtins.head path) entry).form.assigns == dest) value);
      isSequence = path: builtins.length path == 1 && groups ? ${builtins.head path};
      # a definition with higher priority also replaces other spellings of its destination
      replaced = evaluated: lib.mapAttrs
        (dest: paths:
          let
            at = path: lib.getAttrFromPath path evaluated;
            rank = path: (at path).highestPrio;
            defined = builtins.filter (path: rank path < (lib.mkOptionDefault null).priority) paths;
            first = lib.findFirst (path: writesTo dest path (at path).value) null (lib.sortOn rank defined);
          in
          if first == null then [ ] else builtins.filter (path: rank path > rank first) defined)
        spellings;
      static = lib.foldl' lib.recursiveUpdate (ordering // lib.mapAttrs (_: sequence) groups)
        (map (form: lib.setAttrByPath form.path (formOption form)) forms);
      # a definition can read any setting, so only the rendered document drops replaced ones
      options = if writes == [ ] then _: static else
      evaluated: static // {
        _replaced = mkOption {
          type = types.raw;
          internal = true;
          visible = false;
          default = replaced evaluated;
        };
      };
      drops = merged: dest: path: builtins.elem path merged._replaced.${dest};
      get = merged: form:
        let value = lib.getAttrFromPath form.path merged; in
        if form ? assigns && drops merged form.assigns form.path || unset form.path value then null else value;
      getSequence = merged: name: lib.mapNullable
        (builtins.filter (entry: !drops merged (ordered name entry).form.assigns [ name ]))
        merged.${name};
      # remove absent options while retaining named empty bodies and explicit empty lists
      declared = merged:
        let
          sequences = lib.filterAttrs (_: v: v != null)
            (lib.getAttrs (builtins.attrNames ordering) merged // lib.mapAttrs (name: _: getSequence merged name) groups);
          field = form:
            let
              value = get merged form;
              payload = declaredPayload form;
              result =
                if form.identity != null then lib.mapAttrs (_: payload) value
                else if repeated form then map payload value
                else payload value;
            in
            lib.optionalAttrs (value != null && (form.identity == null || value != { }))
              (lib.setAttrByPath form.path result);
        in
        lib.foldl' lib.recursiveUpdate sequences (map field forms);
      occurrencesIn = merged:
        let
          values = byName (get merged) forms;
          # place ordered writes with their field group before later declarations
          sequences = lib.listToAttrs (lib.mapAttrsToList
            (name: group: lib.nameValuePair (builtins.head group).name
              (map (entry: ordered name entry // { name = null; sequence = name; }) (lib.defaultTo [ ] (getSequence merged name))))
            groups);
          occurrences = form:
            let
              value = values.${form.name};
              item = name: value: { inherit form name value; };
            in
            if form.identity != null then lib.mapAttrsToList item value
            else if value == null then [ ]
            else if repeated form then lib.imap0 (position: v: item null v // { inherit position; }) value
            else [ (item null value) ];
          original = lib.concatMap (form: occurrences form ++ (sequences.${form.name} or [ ])) forms;
          spelling = item: item.sequence or item.form.name;
          absent = map (path: builtins.toJSON (lib.concatStringsSep "." path))
            (lib.concatLists (builtins.attrValues (merged._replaced or { }))
              ++ builtins.filter (path: lib.getAttrFromPath path merged == false) switches);
          placed = arrange id absent (if key == null then [ ] else lib.defaultTo [ ] merged.${key}) original;
          # avoid inventing an order between different spellings of one destination
          conflicts = lib.filterAttrs
            (_: xs: !lib.all (item: item.listed) xs && builtins.length (lib.unique (map spelling xs)) > 1)
            (lib.groupBy (item: item.form.assigns) (builtins.filter (item: item.form ? assigns) placed));
          items = lib.imap0
            (index: item: item // { inherit index; entry = lower item.form item.name item.value; })
            placed;
          indices = map (item: item.index) items;
          order =
            if id == scope && presentation ? order
            then presentation.order { inherit lib byId items syntax; }
            else indices;
          keeps = select:
            let chosen = builtins.filter (i: select (builtins.elemAt items i)) order; in
            chosen == builtins.sort builtins.lessThan chosen;
        in
        assert conflicts == { } || throw "Conflicting writes in ${id}: ${lib.concatStringsSep ", "
          (lib.mapAttrsToList
            (_: xs:
              let ordered = lib.findFirst (form: form ? sequence) null (map (item: item.form) xs); in
              lib.concatStringsSep " and " (lib.unique (map spelling xs))
              + lib.optionalString (ordered != null) " (`${ordered.sequence}` keeps an order between them)")
            conflicts)}";
        assert builtins.isList order && builtins.sort builtins.lessThan order == indices
          && keeps (item: item.listed) && keeps (item: item.name == null)
          || throw "Invalid declaration order for ${id}";
        map (i: (builtins.elemAt items i).entry) order;
    in
    { type = submodule options; inherit options forms declared; lower = occurrencesIn; tags = byName lib.id forms; };
  scopes = lib.mapAttrs makeScope definitions;

  byId = builtins.listToAttrs (map (f: lib.nameValuePair f.id f)
    (lib.concatMap (s: s.forms) (builtins.attrValues scopes)));
  selected = scopes.${scope};
  settings = mkOption {
    type = types.nullOr selected.type;
    default = null;
    description = "Structured settings for `${schema.host.name}` scope `${scope}`.";
  };
  # service bindings already have values merged with this option type
  fromMerged = merged:
    let
      declared = if merged == null then null else selected.declared merged;
      items = if merged == null then [ ] else selected.lower merged;
      text = emitItems items;
      # derivation checks run during emission
      document = builtins.seq text { inherit scope items; };
    in
    { inherit declared document text; }
    // lib.optionalAttrs (resolver != null) {
      inherit (resolver { inherit lib document byId ipv6Words; }) resolved peers;
    };
  # options that shape the stock file have no effect once the settings own it
  owns = options: names: value:
    let
      # the stock file has nothing from an option that is reset to an empty default. Merged
      # lines are blank when every module defines an empty string
      empty = value: builtins.elem (if builtins.isString value then lib.trim value else value) [ null "" [ ] { } false ];
      reset = option: lib.all empty option.definitions && empty option.default;
      defined = option: !reset option
        && (option.highestPrio != (lib.mkOptionDefault null).priority || builtins.length option.definitions != 1);
      ignored = map (name: lib.showOption options.${name}.loc) (builtins.filter (name: defined options.${name}) names);
    in
    if ignored == [ ] then value
    else throw "The ${schema.host.name} settings replace the file that ${lib.concatStringsSep ", " ignored} would change. To drop what another module defines, reset the whole option with lib.mkForce";
  eval = modules:
    fromMerged (lib.evalModules { modules = [{ options.settings = settings; }] ++ modules; }).config.settings;
in
assert builtins.isInt schema.format && schema.format == 7 || throw "Polyglot requires schema format 7";
assert names == null || (
  builtins.match names.pattern "" == null &&
    (!(names ? quote) || builtins.match "[!-~]" names.quote != null)
)
  || throw "Invalid identifier syntax";
assert syntax == null || syntax.valid || throw "Invalid grammar";
assert scopes ? ${scope} || throw "Unknown Polyglot scope ${scope}";
assert builtins.attrNames definitions == builtins.attrNames plan && lib.all (id: checkScope id definitions.${id}) (builtins.attrNames definitions) || throw "Invalid Nix plan";
{
  inherit settings eval schema plan;
  inherit (selected) type;
  # check direct callers with the same option types as composed modules
  render = value: (eval [{ settings = value; }]).text;
} // lib.optionalAttrs service { inherit fromMerged owns; }
// lib.optionalAttrs hasTrees { syntax = syntax.constructors; }
  // lib.optionalAttrs (resolver != null) {
  resolve = value: (eval [{ settings = value; }]).resolved;
}
