# BIRD has to report the types that the schema states. Each operand is a variable with its stated
# type, since BIRD converts some constants
{ lib, syntax }:
let
  # children for which BIRD states no type
  samples = {
    bgp_path = "[= 1 =]";
    cmd = "accept;";
    ec_kind = "rt";
    fprefix_set = "192.0.2.0/24+";
    net_ = "192.0.2.0/24";
    rtable = { CF_SYM_KNOWN = [ "validated" ]; };
    term = "a0";
    NUM = "1";
    TEXT = "\"text\"";
    VPN_RD = "64512:1";
  };
  # earlier probes with these literals and MAC addresses crashed the native parser
  skipped = entry: builtins.elem entry.tag [ "BYTETEXT" "MAC_" ] || entry.result or null == "mac";
  entries = builtins.filter (entry: !skipped entry) (lib.concatLists (lib.mapAttrsToList
    (symbol: tags: lib.concatLists (lib.mapAttrsToList (tag: map (types: types // { inherit symbol tag; })) tags))
    syntax.signatures));
  symbols = lib.mapAttrs (_: rules: lib.mapAttrs' (_: rule: lib.nameValuePair rule.tag rule.args) rules) syntax.rules;
  name = i: "a${toString i}";
  spell = { symbol, tag, args, ... }:
    if symbols ? ${symbol} then
      syntax.render symbol
        {
          ${tag} = lib.zipListsWith (child: { i, type }: if type == "any" then samples.${child} else name i)
            symbols.${symbol}.${tag}
            (lib.imap1 (i: type: { inherit i type; }) args);
        }
    else
      "${name 1}.${tag}" + lib.optionalString (symbol == "CF_SYM_METHOD_ARGS")
        "(${lib.concatStringsSep ", " (lib.imap1 (i: _: name (i + 1)) (builtins.tail args))})";
  declare = type: if type == "set" then "int set" else type;
  define = id: args: body: "function sample${toString id}(int a0"
    + lib.concatStrings (lib.imap1 (i: type: lib.optionalString (type != "any") "; ${declare type} ${name i}") args)
    + ") { ${body} }";
  use = entry: if entry ? result then "if defined(${spell entry}) then accept;" else spell entry;
  # no operand has this type
  other = "rd";
in
{
  accepted = lib.imap0 (id: entry: define id entry.args (use entry)) entries;
  refused = lib.concatMap
    (entry:
      let wrong = if entry.result == other then "int" else other; in
      lib.optional (entry ? result)
        {
          text = define 0 entry.args "${wrong} value = ${spell entry};";
          message = "must be of type ${wrong}, got type ${entry.result}";
        }
      ++ lib.concatLists (lib.imap1
        (i: type: lib.optional (type != "any") {
          text = define 0 (lib.imap1 (n: t: if n == i then other else t) entry.args) (use entry);
          # another receiver has other methods, which BIRD reports in several ways
          message =
            if symbols ? ${entry.symbol} then "must be of type ${type}, got type ${other}"
            else lib.optionalString (i > 1) "of '${entry.tag}' expected";
        })
        entry.args))
    entries;
}
