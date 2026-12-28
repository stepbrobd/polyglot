# shellcheck shell=bash
: "${out:?}" "${renders:?}"

digest=$(jq -er '.source.files["descriptors.json"]' "$out/schema.json")
echo "$digest  $out/descriptors.json" | sha256sum --check
jq '(.scopes.named[] | select(.name == "zone-primary")).name = "zone-"' "$out/schema.json" > incomplete.json
expectFailure 'empty Nix option name' polyglot inspect --schema incomplete.json
jq -e '
  def names($scope; $reason):
    [.entries[] | select(.scope == $scope and .facts.discrepancy == $reason) | .name] | sort;
  def clause($scope; $name):
    .entries[] | select(.scope == $scope and .name == $name) | .facts.descriptor;
  ([.entries[] | select(.scope | startswith("zone.")) | .scope] | unique | length) == 9 and
  (clause("named"; "acl").fields | map(.codec)) == ["string", "aml"] and
  (clause("view"; "zone").fields | map(.codec)) == ["string", "other", "zone-map"] and
  clause("view"; "match-clients").codec == "aml" and
  clause("zone.primary"; "file").codec == "quoted" and
  clause("options"; "port").codec == "uint32" and
  (clause("named.controls"; "inet").fields | map(.codec)) ==
    ["other","keyword","optional-keyword","optional-keyword"] and
  (clause("options"; "catalog-zones").fields[0].fields[0].fields[] |
    select(.name == "default-masters") | .flags) == ["nodoc"] and
  clause("options"; "recursion").codec == "boolean" and
  clause("options"; "check-names").flags == ["multi"] and
  clause("zone.primary"; "check-names").choices == ["fail", "warn", "ignore"] and
  names("named"; "hidden") == ["masters", "parental-agents", "primaries", "zone"] and
  (names("options"; "build-enabled") | index("dnstap-identity") != null) and
  names("options"; "build-disabled") == ["geoip-directory", "lmdb-mapsize"]
' "$out/evidence.json"

jq -e '
  def forms($scope; $name):
    .alternatives[] | select(.scope == $scope and .name == $name) | .facts.projection.forms;
  def zones($scope):
    [.trace | to_entries[] | select(.value.scope == $scope and
      (.value.identity == "name" or .value.name == "zone-block") and (.value.name | startswith("zone-"))) | .key] | sort;
  (forms("zone.in-view";"in-view") | sort) == ["view.zone-in-view", "zone.block.in-view"] and
  (.alternatives | length) == 918 and
  (all(.alternatives[].facts.projection; (.status == "constructor" and (.forms | length) > 0) or .status == "outside")) and
  (.trace["fields.default-masters.entry"].nixos.paths |
    any(. == ["services","bind","settings","options","catalog-zones","zones","*","default-masters"])) and
  (.trace["remote.server"].nixos.paths | any(.[-1] == "server")) and
  ([.trace | to_entries[] | select(.value.name == "include")] | length) == 31 and
  ([.trace | to_entries[] | select(.value.name == "continue")] | length) == 31 and
  (.trace["zone.in-view.forwarders"].nixos.status == "generated") and
  forms("named";"zone") == zones("named") and forms("view";"zone") == zones("view") and
  forms("view";"zone-statistics") == ["view.zone-statistics"]
' "$out/inventory.json"

# every generated form must occur in a config parsed by the native checker
jq -e --slurpfile cases "$renders" '
  $cases[0].documents as $docs |
  [$docs | del(.unix) | .[].document | .. | objects | .form // empty] as $seen |
  ((.trace | keys) - $seen) == ["named.controls.unix"] and
  any($docs.unix.document | .. | objects; .form == "named.controls.unix")
' "$out/inventory.json"

# an unquoted terminal backslash is legal in an ACL name but invalid in a domain name
echo 'options { disable-empty-zone a.example\; };' > "$TMPDIR/dangling.conf"
expectFailure 'invalid name' named-checkconf "$TMPDIR/dangling.conf"

# exercise both directions of the build discrepancy and one hidden top-level form
echo 'primaries upstreams { 192.0.2.1; }; options { dnstap-identity "edge"; };' > "$TMPDIR/enabled.conf"
named-checkconf -p "$TMPDIR/enabled.conf" > "$TMPDIR/normalized"
grep -F 'primaries "upstreams"' "$TMPDIR/normalized"
grep -F 'dnstap-identity "edge";' "$TMPDIR/normalized"
echo 'options { geoip-directory none; };' > "$TMPDIR/disabled.conf"
expectFailure "option 'geoip-directory' was not enabled at compile time" named-checkconf "$TMPDIR/disabled.conf"

jq 'del(.clauses[] | select(.scope == "options" and .name == "recursion"))' \
  "$out/descriptors.json" > "$TMPDIR/dropped.json"
expectFailure recursion polyglot inventory --host bind --source . --descriptors "$TMPDIR/dropped.json"

# raw inventory remains available when a port check needs review
rejectPortEvidence() {
  jq "$1" "$out/descriptors.json" > "$TMPDIR/ports.json"
  polyglot inventory --host bind --source . --descriptors "$TMPDIR/ports.json" > "$TMPDIR/inventory.json"
  polyglot diff "$out/evidence.json" "$TMPDIR/inventory.json" > "$TMPDIR/delta.json"
  jq -e '(.changed | map(.kind)) == ["probe"]' "$TMPDIR/delta.json"
  expectFailure "$2" polyglot inspect --host bind --source . --descriptors "$TMPDIR/ports.json"
}
rejectPortEvidence '.source.files["lib/isc/parseint.c"] = ("0" * 64)' 'lib/isc/parseint.c: stale BIND probe'
rejectPortEvidence 'del(.ports)' 'BIND descriptors is missing field "ports"'
rejectPortEvidence 'del(.ports["tls-port"])' 'port observations is missing field "tls-port"'
rejectPortEvidence '.ports.socket.rejected += [0]' 'unexpected native port results for socket'
rejectPortEvidence '.ports.port.exact -= 1' 'unexpected native port results for port'
rejectPortEvidence '.ports["http-port"].rejected[0] = 65534' 'unexpected native port results for http-port'

cp doc/misc/options "$TMPDIR/options"
sed '/^[[:space:]]*server-id /{p;s/server-id/future-id/;}' "$TMPDIR/options" > doc/misc/options
jq '
  def option($name): .clauses[] | select(.scope == "options" and .name == $name);
  def product($name; $item): {name: $name, type: "tuple", flags: [], codec: "tuple", fields: [$item], choices: [], syntax: ""};
  option("server-id") as $id |
  (option("port") | del(.scope) | .name = "count") as $count |
  .clauses += [
    ($id | .name = "future-id"),
    ($id | .name = "hidden-id" | .flags = ["nodoc"]),
    (product("future-product"; product("fresh"; $count)) | .scope = "options" | .flags = ["nodoc"])
  ]
' \
  "$out/descriptors.json" > "$TMPDIR/future.json"
polyglot inspect --host bind --source . --descriptors "$TMPDIR/future.json" > "$TMPDIR/extra.json"
jq -e '
  .trace["options.future-id"] as $new |
  $new.args == .trace["options.server-id"].args and
  $new.args == .trace["options.hidden-id"].args and
  .trace["options.future-product"].args[0].scope == "fields.fresh" and
  .trace["fields.fresh.entry"].args[0].name == "count" and
  $new.nixos.status == "generated" and
  (.trace[$new.args[0].scope + ".keyword"].nixos.paths | any(.[-2] == "future-id"))
' "$TMPDIR/extra.json"
substituteInPlace doc/misc/options --replace-fail 'future-id ( <quoted_string> | none | hostname )' 'future-id ( <quoted_string> | none )'
expectFailure 'options.future-id disagrees with configured syntax' polyglot inspect --host bind --source . --descriptors "$TMPDIR/future.json"
mv "$TMPDIR/options" doc/misc/options

# cfg_parse_mapbody sees names differing only in case as the same clause
sed 's/"future-id"/"RECURSION"/g' "$TMPDIR/future.json" > "$TMPDIR/repeated.json"
expectFailure 'duplicate BIND descriptor' polyglot inspect --host bind --source . --descriptors "$TMPDIR/repeated.json"
jq '
  del(.clauses[] | select(.name == "future-id")) |
  (.clauses[] | select(.name == "future-product") | .fields[0].name) = "default-primaries"
' "$TMPDIR/future.json" > "$TMPDIR/hidden.json"
expectFailure 'duplicate scope "fields.default-primaries"' polyglot inspect --host bind --source . --descriptors "$TMPDIR/hidden.json"

# compare all direct names with the upstream converter, including exclusions
compareNames() {
  python3 doc/misc/parsegrammar.py "doc/misc/$1" \
    | jq --arg key "$2" '.[$key]._mapbody | keys' > "$TMPDIR/upstream"
  jq --arg key "$3" --arg file "doc/misc/$1" '
    [(.scopes[$key][] | select(.origins[0].path == $file) | .name), (.excluded[] | select(.scope == $key and .origin.path == $file) | .name)] | sort
  ' "$out/schema.json" > "$TMPDIR/discovered"
  diff -u "$TMPDIR/upstream" "$TMPDIR/discovered"
}
compareNames options options options
compareNames options view view
for file in doc/misc/*.zoneopt; do
  kind=$(basename "$file" .zoneopt)
  compareNames "$kind.zoneopt" zone "zone.$kind"
done
jq -e '
  def zones($root):
    [.scopes[$root][] | select(.origins[0].path | endswith(".zoneopt")) |
     .name == ("zone-" + (.origins[0].path | split("/")[-1] | rtrimstr(".zoneopt")))];
  all(zones("named")[],zones("view")[]; .) and
  (zones("named")|length) == 8 and (zones("view")|length) == 9 and
  ([.excluded[] | select(.reason == "not configured")] | length) == 8 and
  ([.excluded[] | select(.reason == "ancient")] | length) == 109 and
  ([.scopes[][] | select(.origins[0].path == "descriptors.json")] | length) == 7
' "$out/schema.json"
jq -e '
  .options["options.check-names"] as $o | .options["zone.primary.check-names"] as $z |
  $o.docs.anchor == $z.docs.anchor and $o.source != $z.source and
  ($o.args | length) == 2 and ($z.args | length) == 1 and
  .coverage.options.direct == 225 and .coverage["zone.primary"].direct == 52 and
  .options["options.allow-query"].trace.structure == "series" and
  .options["options.server-id"].trace.structure == "variant" and
  .options["options.forward"].trace.nixos.status == "delegated" and
  .options["zone.primary.check-names"].trace.nixos.status == "generated" and
  (.options["zone.primary.file"].trace.nixos.paths | length) == 2 and
  .options["options.directory"].trace.nixos.status == "delegated" and
  .options["named.controls"].trace.nixos.status == "missing" and
  (.options["named.key.secret"].trace.local.notice | contains("Nix store"))
' "$out/docs/options.json"

rejectReplacement lib/isccfg/namedconf.c 'parse_remoteselement(' 'read_remoteselement(' \
  'lib/isccfg/namedconf.c: expected one complete definition of parse_remoteselement'

rejectReplacement lib/isccfg/namedconf.c 'strcasecmp(TOKEN_STRING(pctx), "zonesub") == 0' \
  'strcasecmp(TOKEN_STRING(pctx), "self") == 0' 'in parse_matchtype'
rejectReplacement lib/isccfg/namedconf.c 'strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) != 0' \
  'strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) == 0' 'in cfg_parse_rpz_policy'
rejectReplacement lib/isccfg/namedconf.c 'strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) != 0' \
  $'/*\nif (strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) != 0) {\n*/ strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) == 0' 'in cfg_parse_rpz_policy'
rejectReplacement lib/isccfg/namedconf.c 'if (!has_none)' 'if (has_none)' 'in parse_querysource'
rejectReplacement lib/isccfg/namedconf.c 'return cfg_parse_bracketed_list(pctx, type, ret);' \
  '(void)"return cfg_parse_bracketed_list(pctx, type, ret);"; return ISC_R_UNEXPECTEDTOKEN;' 'in parse_updatepolicy'
rejectReplacement lib/isccfg/namedconf.c 'if (obj->value.tuple[fn] == NULL &&' \
  'if (f->flags == 0 && obj->value.tuple[fn] == NULL &&' 'in cfg_parse_kv_tuple'

rejectReplacement lib/isccfg/check.c \
  'if (cfg_obj_asuint32(portobj) >= UINT16_MAX)' 'if (cfg_obj_asuint32(portobj) > UINT16_MAX)' \
  'lib/isccfg/check.c: stale options.port'

rejectReplacement lib/isc/netaddr.c '0xff >> nbits' '0xff >> (nbits + 1)' 'in isc_netaddr_prefixok'
rejectReplacement lib/isc/netscope.c 'llz & 0xffffffffUL' 'llz & 255UL' 'in isc_netscope_pton'
rejectReplacement lib/isccfg/check.c 'if (na.family != AF_INET6)' 'if (na.family == AF_INET6)' 'in check_dns64'
rejectReplacement lib/isccfg/parser.c \
  'return result == ISC_R_SUCCESS || result == ISC_R_IPV4PREFIX;' 'return result == ISC_R_SUCCESS;' 'in cfg_lookingat_netaddr'
rejectProbeEdit() {
  rejectReplacement "$1" "$2" "$3" "$1: stale BIND probe"
}
rejectProbeEdit lib/isccfg/namedconf.c '{ "types", &cfg_type_rrtypelist, 0 }' '{ "types", &cfg_type_ustring, 0 }'
rejectProbeEdit lib/isccfg/parser.c \
  'pctx->line = isc_lex_getsourceline(pctx->lexer);' \
  'pctx->line = isc_lex_getsourceline(pctx->lexer); pctx->token.value.as_ulong &= 255;'
rejectProbeEdit lib/isc/netaddr.c 'nbytes++;' 'nbytes += 1;'
rejectProbeEdit lib/isc/netscope.c 'uint32_t zone = 0;' 'uint32_t zone = 1;'
rejectProbeEdit lib/isc/lex.c 'tokenp->value.as_ulong =' 'tokenp->value.as_ulong = (uint8_t)'
rejectProbeEdit lib/isc/parseint.c '*uip = r;' '*uip = (uint8_t)r;'
rejectProbeEdit lib/isc/include/isc/lex.h 'unsigned long' 'unsigned char'
rejectProbeEdit lib/isccfg/include/isccfg/grammar.h $'uint32_t\t uint32;' $'uint8_t\t uint32;'
rejectReplacement bin/named/server.c 'if (val > UINT16_MAX)' 'if (val >= UINT16_MAX)' \
  'bin/named/server.c: stale port check'
rejectReplacement bin/named/server.c 'if (val > UINT16_MAX)' \
  $'/*\nif (val > UINT16_MAX) {\n*/\nif (val >= UINT16_MAX)' 'bin/named/server.c: stale port check'
