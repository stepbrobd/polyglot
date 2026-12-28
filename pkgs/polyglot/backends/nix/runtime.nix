{ lib, schema, plan, scope ? schema.root, presentation ? null, resolver ? null, service ? false }:
let
  inherit (lib) mkOption types;

  byName = f: entries: builtins.listToAttrs (map (x: lib.nameValuePair x.name (f x)) entries);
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

  program =
    if (schema.program or null) == null then null
    else import ./program.nix { inherit lib identifier template validTemplate; spec = schema.program; };
  identifier = arg: types.addCheck
    (types.strMatching "[a-zA-Z_][a-zA-Z0-9_]*")
    (s: builtins.stringLength s <= arg.max_length);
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
  ip = s: builtins.match ipv4 s != null || ipv6 s;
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
  network = s:
    let
      pieces = lib.splitString "/" s;
      address = builtins.head pieces;
      length = lib.last pieces;
    in
    ip address && (builtins.length pieces == 1 || (
      builtins.length pieces == 2 && builtins.match "(0|[1-9][0-9]{0,2})" length != null
      && aligned address (builtins.fromJSON length)
    ));
  integer = arg: types.oneOf (map
    (r: types.ints.between (builtins.head r) (builtins.elemAt r 1))
    arg.ranges);
  kinds = {
    inherit identifier;
    symbol = identifier;
    boolean = _: types.bool;
    inherit integer;
    integer_expr = arg: types.either (integer arg) (types.attrTag {
      symbol = mkOption {
        type = identifier arg;
        description = "Name of an integer constant.";
      };
    });
    quoted = arg: types.addCheck types.str (s:
      (!arg.nonempty || s != "") &&
        builtins.match "[^\"\n\r]*" s != null && (arg.allow_backslash || !lib.hasInfix "\\" s));
    enum = arg: types.enum arg.tokens;
    lexeme = arg: types.strMatching arg.pattern;
    escaped = _: types.strMatching "([^\\\\]|\\\\[^\"])*";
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
    named_choice = arg: types.either (types.enum arg.tokens) (types.attrTag {
      ${arg.tag} = mkOption {
        type = identifier arg;
        description = "Name of the referenced `${arg.tag}`.";
      };
    });
    ip = _: types.addCheck types.str ip // {
      description = "IPv4 or IPv6 address";
    };
    network = _: types.addCheck types.str network // {
      description = "IPv4 or IPv6 address with optional prefix length";
    };
    variant = arg: variantType [ ] arg.scope;
    series = arg: types.listOf (variantType [ ] arg.scope);
    ipv6 = _: types.addCheck types.str ipv6 // {
      description = "IPv6 address";
    };
    ipv4 = _: types.strMatching ipv4 // {
      description = "IPv4 address in canonical dotted decimal";
    };
    block = arg: scopes.${arg.scope}.type;
  } // lib.optionalAttrs (program != null) program.kinds;
  argType = arg:
    let base = kinds.${arg.kind} arg; in
    if arg ? alternatives then types.either base (types.enum arg.alternatives) else base;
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
      types.attrTag (byName tag scopes.${id}.forms);

  payloadFields = form: {
    inline = lib.findFirst (arg: arg.name == form.inline) null form.args;
    args = builtins.filter (arg: arg.name != form.key && arg.name != form.inline) form.args;
  };
  payloadType = visited: form:
    let
      fieldType = arg:
        if arg.kind == "series" then types.listOf (variantType visited arg.scope)
        else if arg.kind == "variant" then variantType visited arg.scope
        else argType arg;
      inherit (payloadFields form) inline args;
      option = arg: mkOption ({
        type = if arg ? optional_prefix then types.nullOr (fieldType arg) else fieldType arg;
        description = "Argument `${arg.name}` of `${form.id}`.";
      } // (if arg ? optional_prefix then { default = null; } else program.defaults.${arg.kind} or { }));
      children = if inline == null then { } else scopes.${inline.scope}.options;
    in
    if inline != null && args == [ ] then fieldType inline
    else types.submodule { options = byName option args // children; };

  # reject unsupported operations even when the user omits the corresponding setting
  validVariant = form:
    let field = plan.${form.id}; in
    field.path == [ form.name ] && field.delegated == null && field.key == null
    && form.cardinality == "optional" && !(field ? sequence);
  supported = form:
    builtins.elem form.cardinality [ "optional" "many" ]
    && lib.all (arg: kinds ? ${arg.kind} && (!builtins.elem arg.kind [ "block" "variant" "series" ] || schema.scopes ? ${arg.scope})) form.args
    && lib.all
      (arg: !builtins.elem arg.kind [ "variant" "series" ] || lib.all validVariant schema.scopes.${arg.scope}.forms)
      form.args
    && lib.all
      (arg: !(arg ? optional_prefix) || (
        builtins.isString arg.optional_prefix && !builtins.elem arg.kind [ "block" "variant" "series" "parameters" "locals" "commands" ]
        && arg.name != (form.identity or null)
      ))
      form.args
    && (program == null || program.supports form.args)
    && validTemplate (map (arg: arg.name) form.args) form.emit
    || throw "Polyglot cannot interpret form ${form.id}";

  source = o:
    "${o.path}:${toString o.line}"
    + lib.optionalString ((o.column or null) != null) ":${toString o.column}"
    + lib.optionalString (o.line != o.last) "-${toString o.last}";
  repeated = form: form.cardinality == "many" && !(form ? sequence);
  formOption = form:
    let
      item = payloadType [ ] form;
      field = if repeated form then types.listOf item else item;
      keyed = form.key != null;
      key = lib.findFirst (arg: arg.name == form.key) null form.args;
      grammar = builtins.head form.origins;
      base = schema.build.source_url or null;
      sources = lib.concatMapStringsSep ", " (o: "`${source o}`") form.origins;
      links = lib.optional (form.docs != null && form.docs ? anchor) "[Manual](${form.docs.anchor})"
        ++ lib.optional (base != null) "[Declaration](${base}/${grammar.path}#L${toString grammar.line})";
    in
    mkOption ({
      type = if keyed then types.attrsOf item else types.nullOr field;
      default = if keyed then { } else null;
      description = lib.optionalString (form ? notice) "**${form.notice}**\n\n"
        + lib.optionalString (form.docs != null && (form.docs.relation or "direct") == "direct") "${form.docs.text}\n\n"
        + lib.optionalString (form ? review && form.review != null) "${form.review}\n\n"
        + "`${form.id}` from ${sources}."
        + lib.optionalString (links != [ ]) ("\n\n" + lib.concatStringsSep " | " links);
    } // lib.optionalAttrs keyed {
      apply = instances:
        let
          names = builtins.attrNames instances;
          invalid = lib.findFirst (n: !(argType key).check n) null names;
        in
        assert invalid == null || throw "Invalid ${form.id} name '${invalid}'";
        assert form.cardinality == "many" || builtins.length names <= 1
          || throw "Polyglot expected at most one ${form.id}";
        instances;
    });

  lowerChoice = id: entry:
    let name = builtins.head (builtins.attrNames entry); in
    lower scopes.${id}.tags.${name} null entry.${name};
  projectArg = block: choice: arg: value:
    if arg.kind == "block" then block scopes.${arg.scope} value
    else if arg.kind == "variant" then choice arg.scope value
    else if arg.kind == "series" then map (choice arg.scope) value
    else value;
  lowerArg = projectArg (scope: scope.lower) lowerChoice;
  declaredArg = projectArg (scope: scope.declared)
    (id: lib.mapAttrs (name: declaredPayload scopes.${id}.tags.${name}));
  declaredPayload = form: value:
    let
      inherit (payloadFields form) inline args;
      present = builtins.filter (arg: value.${arg.name} != null) args;
      headers = byName (arg: declaredArg arg value.${arg.name}) present;
      body = declaredArg inline value;
    in
    if inline == null then headers else if args == [ ] then body else headers // body;
  lower = form: identity: value:
    let
      get = arg:
        if arg.name == form.key then identity
        else if arg.name == form.inline then value
        else value.${arg.name};
      present = arg: !(arg ? optional_prefix) || get arg != null;
    in
    # force the submodule check even for an empty or identity-only payload
    builtins.seq value {
      form = form.id;
      args = byName (arg: lowerArg arg (get arg)) (builtins.filter present form.args);
    };

  emitScalar = arg: value:
    if arg ? alternatives && builtins.elem value arg.alternatives then value
    else if arg.kind == "boolean" then (if value then arg.yes else arg.no)
    else if arg.kind == "variant" then emit value
    else if arg.kind == "series" then
      lib.concatMapStringsSep arg.separator
        (entry: emit entry + arg.terminator)
        value
    else if arg.kind == "block" then emitItems value
    else if arg.kind == "named_choice" && builtins.isAttrs value then arg.prefix + value.${arg.tag}
    else if arg.kind == "integer_expr" && builtins.isAttrs value then value.symbol
    else if arg.kind == "braced" then "{${value}}"
    else if arg.kind == "escaped" then "\"" + builtins.replaceStrings [ "\"" ] [ "\\\"" ] value + "\""
    else if arg.kind == "quoted" then "\"${value}\""
    else toString value;
  emit = item:
    let
      form = byId.${item.form};
      inherit (item) args;
      code = if program == null then { } else program.render form.args args;
      slot = arg:
        if args ? ${arg.name} then
          code.${arg.kind} or ((arg.optional_prefix or "") + emitScalar arg args.${arg.name})
        else "";
    in
    lib.warnIf (service && form ? notice) "${form.id} ${form.notice}" (template form.emit (byName slot form.args));
  emitItems = lib.concatMapStringsSep "\n" emit;

  # A prefix collision would silently merge an option with its descendants.
  checkScope = spec:
    let
      valid = f:
        let
          field = plan.${f.id};
          payload = builtins.filter (arg: arg.name != field.key) f.args;
          inline = lib.findFirst (arg: arg.name == field.inline) null payload;
          headers = map (arg: arg.name) (builtins.filter (arg: arg.name != field.inline) payload);
          distinct = child:
            let path = plan.${child.id}; in
            !builtins.elem (builtins.head path.path) headers && !builtins.elem (path.sequence or null) headers;
        in
        supported f && plan ? ${f.id} && field.path != [ ]
        && field.key == (f.identity or null)
        && (!(field ? sequence) || (field.sequence != "" && f.cardinality == "many" && f ? assigns && field.key == null))
        && (field.inline == null || (inline != null && !(inline ? optional_prefix) && (
          headers == [ ] || (inline.kind == "block" && lib.all distinct schema.scopes.${inline.scope}.forms)
        )));
      fields = map (f: plan.${f.id}) spec.forms;
      sequences = lib.unique (lib.concatMap (p: lib.optional (p ? sequence) [ p.sequence ]) fields);
      paths = builtins.sort builtins.lessThan (map (p: p.path) fields ++ sequences);
      separate = prev: path: lib.take (builtins.length prev) path != prev;
    in
    lib.allUnique (map (f: f.name) spec.forms) && lib.all valid spec.forms
    && (paths == [ ] || lib.all lib.id (lib.zipListsWith separate paths (builtins.tail paths)));

  # Lower once, after module merging. Only identity-bearing forms may be scheduled.
  makeScope = id: spec:
    let
      configured = map (form: form // plan.${form.id}) spec.forms;
      forms = builtins.filter (form: !(service && form.delegated != null)) configured;
      groups = lib.groupBy (f: f.sequence) (builtins.filter (f: f ? sequence) forms);
      sequence = _: group: mkOption {
        type = types.nullOr (types.listOf (types.attrTag (byName
          (f: mkOption {
            type = payloadType [ ] f;
            inherit (formOption f) description;
          })
          group)));
        default = null;
        description = "Explicitly ordered writes. Keep each destination here or in its named options.";
      };
      options = lib.foldl' lib.recursiveUpdate (lib.mapAttrs sequence groups)
        (map (form: lib.setAttrByPath form.path (formOption form)) forms);
      writes = builtins.filter (f: f ? assigns) forms;
      # remove absent options while retaining named empty bodies and explicit empty lists
      declared = merged:
        let
          sequences = lib.filterAttrs (_: v: v != null) (lib.getAttrs (builtins.attrNames groups) merged);
          field = form:
            let
              value = lib.getAttrFromPath form.path merged;
              payload = declaredPayload form;
              result =
                if form.key != null then lib.mapAttrs (_: payload) value
                else if repeated form then map payload value
                else payload value;
            in
            lib.optionalAttrs (value != null && (form.key == null || value != { }))
              (lib.setAttrByPath form.path result);
        in
        lib.foldl' lib.recursiveUpdate sequences (map field forms);
      occurrencesIn = merged:
        let
          values = byName (form: lib.getAttrFromPath form.path merged) forms;
          explicit = lib.concatLists (lib.mapAttrsToList
            (name: group:
              let
                tags = byName lib.id group;
                update = entry:
                  let tag = builtins.head (builtins.attrNames entry); in
                  { form = tags.${tag}; name = null; value = entry.${tag}; };
              in
              map update (lib.defaultTo [ ] merged.${name}))
            groups);
          # avoid inventing an order between a named write and another spelling
          active = builtins.filter (f: values.${f.name} != null) writes;
          destinations = map (f: f.assigns) active ++ lib.unique (map (item: item.form.assigns) explicit);
          conflicts = builtins.attrNames (lib.filterAttrs (_: xs: builtins.length xs > 1)
            (lib.groupBy lib.id destinations));
          occurrences = form:
            let
              value = values.${form.name};
              item = name: value: { inherit form name value; };
            in
            if form.key != null then lib.mapAttrsToList item value
            else if value == null then [ ]
            else if repeated form then lib.imap0 (position: v: item null v // { inherit position; }) value
            else [ (item null value) ];
          items = lib.imap0 (index: item: item // { inherit index; }) (lib.concatMap occurrences forms ++ explicit);
          indices = map (item: item.index) items;
          order =
            if id == scope && presentation != null
            then presentation { inherit lib schema plan values items; }
            else indices;
          valid = index: original:
            (builtins.elemAt items index).name != null || index == original;
          lowerAt = index:
            let item = builtins.elemAt items index; in
            lower item.form item.name item.value;
        in
        assert conflicts == [ ] || throw "Conflicting writes to ${lib.concatStringsSep ", " conflicts}";
        assert builtins.isList order && builtins.sort builtins.lessThan order == indices
          && lib.all lib.id (lib.zipListsWith valid order indices)
          || throw "Invalid schedule for ${id}";
        map lowerAt order;
    in
    { type = types.submodule { inherit options; }; inherit options forms declared; lower = occurrencesIn; tags = byName lib.id forms; };
  scopes = lib.mapAttrs makeScope schema.scopes;

  byId = builtins.listToAttrs (map (f: lib.nameValuePair f.id f)
    (lib.concatMap (s: s.forms) (builtins.attrValues scopes)));
  selected = scopes.${scope};
  settings = mkOption {
    type = types.nullOr selected.type;
    default = null;
    description = "Structured settings for `${schema.language}` scope `${scope}`.";
  };
  # service bindings already have values merged with this option type
  fromMerged = merged:
    let
      declared = if merged == null then null else selected.declared merged;
      document = { inherit scope; items = if merged == null then [ ] else selected.lower merged; };
    in
    { inherit declared document; text = emitItems document.items; }
    // lib.optionalAttrs (resolver != null) { resolved = resolver { inherit lib document byId ipv6Words; }; };
  eval = modules:
    fromMerged (lib.evalModules { modules = [{ options.settings = settings; }] ++ modules; }).config.settings;
in
assert builtins.isInt schema.format && schema.format == 1 || throw "Polyglot requires schema format 1";
assert scopes ? ${scope} || throw "Unknown Polyglot scope ${scope}";
assert lib.all checkScope (builtins.attrValues schema.scopes) || throw "Invalid Nix plan";
{
  inherit settings eval schema plan;
  inherit (selected) type;
  # check direct callers with the same option types as composed modules
  render = value: (eval [{ settings = value; }]).text;
} // lib.optionalAttrs service { inherit fromMerged; }
  // lib.optionalAttrs (resolver != null) {
  resolve = value: (eval [{ settings = value; }]).resolved;
}
