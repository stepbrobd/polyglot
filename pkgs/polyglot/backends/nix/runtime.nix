{ lib, schema, scope ? schema.root, presentation ? null }:
let
  inherit (lib) mkOption types;

  byName = f: entries: builtins.listToAttrs (map (x: lib.nameValuePair x.name (f x)) entries);
  scalar = form: map (arg: arg.name) form.args == [ "value" ];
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
  kinds = {
    inherit identifier;
    boolean = _: types.bool;
    integer = arg: types.oneOf (map
      (r: types.ints.between (builtins.head r) (builtins.elemAt r 1))
      arg.ranges);
    enum = arg: types.enum arg.tokens;
    word = _: types.strMatching "[a-zA-Z0-9._-]+";
    named_choice = arg: types.either (types.enum arg.tokens) (types.attrTag {
      ${arg.tag} = mkOption {
        type = identifier arg;
        description = "Name of the referenced `${arg.tag}`.";
      };
    });
    ipv4 = _: types.strMatching (lib.concatStringsSep "[.]" (lib.replicate 4 octet)) // {
      description = "IPv4 address in canonical dotted decimal";
    };
    block = arg: scopes.${arg.scope}.type;
  } // lib.optionalAttrs (program != null) program.kinds;
  argType = arg: kinds.${arg.kind} arg;
  arguments = form: byName
    (arg: mkOption ({
      type = argType arg;
      description = "Argument `${arg.name}` of `${form.id}`.";
    } // (program.defaults.${arg.kind} or { })))
    form.args;
  formType = form:
    if scalar form then argType (builtins.head form.args)
    else types.submodule { options = arguments form; };

  # reject unsupported operations even when the user omits the corresponding setting
  supported = form:
    builtins.elem form.cardinality [ "optional" "many" ]
    && lib.all (arg: kinds ? ${arg.kind} && (arg.kind != "block" || schema.scopes ? ${arg.scope})) form.args
    && (program == null || program.supports form.args)
    && validTemplate (map (arg: arg.name) form.args) form.emit
    || throw "Polyglot cannot interpret form ${form.id}";

  source = o:
    "${o.path}:${toString o.line}"
    + lib.optionalString ((o.column or null) != null) ":${toString o.column}"
    + lib.optionalString (o.line != o.last) "-${toString o.last}";
  formOption = ordered: form:
    let
      item = formType form;
      field = if form.cardinality == "many" then types.listOf item else item;
      grammar = builtins.head form.origins;
      base = schema.build.source_url or null;
      sources = lib.concatMapStringsSep ", " (o: "`${source o}`") form.origins;
      links = lib.optional (form.docs != null && form.docs ? anchor) "[Manual](${form.docs.anchor})"
        ++ lib.optional (base != null) "[Declaration](${base}/${grammar.path}#L${toString grammar.line})";
    in
    mkOption ({
      type = if ordered then item else types.nullOr field;
      description = lib.optionalString (form.docs != null) "${form.docs.text}\n\n"
        + lib.optionalString (form ? review && form.review != null) "${form.review}\n\n"
        + "`${form.id}` from ${sources}."
        + lib.optionalString (links != [ ]) ("\n\n" + lib.concatStringsSep " | " links);
    } // lib.optionalAttrs (!ordered) { default = null; });

  emitArg = arg: value:
    if arg.kind == "boolean" then (if value then arg.yes else arg.no)
    else if arg.kind == "block" then scopes.${arg.scope}.render value
    else if arg.kind == "named_choice" && builtins.isAttrs value then arg.prefix + value.${arg.tag}
    else toString value;
  emit = form: value:
    let
      args = if scalar form then { inherit value; } else value;
      code = if program == null then { } else program.render form.args args;
      slots = byName (arg: code.${arg.kind} or (emitArg arg args.${arg.name})) form.args;
    in
    template form.emit slots;

  # use the declared presentation order and drop absent fields only after merging
  namedItems = forms: values: lib.concatMap
    (form:
      let value = values.${form.name}; in
      if value == null then [ ]
      else if form.cardinality == "many" then map (emit form) value
      else [ (emit form value) ])
    forms;
  orderedItems = forms: values:
    let
      table = byName lib.id forms;
      tag = item: builtins.head (builtins.attrNames item);
      groups = builtins.groupBy tag values;
      duplicate = lib.findFirst
        (name: table.${name}.cardinality == "optional" && builtins.length groups.${name} > 1)
        null
        (builtins.attrNames groups);
    in
    if duplicate != null then throw "Polyglot expected at most one ${table.${duplicate}.id}"
    else map (item: let name = tag item; in emit table.${name} item.${name}) values;

  scopes = lib.mapAttrs
    (_: spec:
      let
        ordered = spec.view == "ordered";
        options = byName (formOption ordered) spec.forms;
        items = if ordered then orderedItems else namedItems;
      in
      {
        inherit options;
        fields = byName arguments spec.forms;
        type = if ordered then types.listOf (types.attrTag options) else types.submodule { inherit options; };
        render = values: lib.concatStringsSep "\n" (items spec.forms values);
      })
    schema.scopes;

  selected = if presentation == null then scopes.${scope} else presentation { inherit lib scopes; };
  settings = mkOption {
    type = types.nullOr selected.type;
    default = null;
    description = "Structured settings for `${schema.language}` scope `${scope}`.";
  };
  eval = modules:
    let
      result = lib.evalModules { modules = [{ options.settings = settings; }] ++ modules; };
      values = result.config.settings;
    in
    if values == null then "" else selected.render values;
in
assert builtins.isInt schema.format && schema.format == 0 || throw "Polyglot requires schema format 0";
assert scopes ? ${scope} || throw "Unknown Polyglot scope ${scope}";
assert lib.all
  (s: builtins.elem s.view [ "named" "ordered" ]
    && lib.allUnique (map (f: f.name) s.forms)
    && lib.all supported s.forms)
  (builtins.attrValues schema.scopes) || throw "Unsupported Polyglot scope view";
{
  inherit settings eval;
  inherit (selected) type;
  # check direct callers with the same option types as composed modules
  render = value: eval [{ settings = value; }];
}
