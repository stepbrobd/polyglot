# shellcheck shell=bash
# Bison positional references such as $4 are literal grammar text
# shellcheck disable=SC2016
: "${out:?}" "${profile:?}" "${staticSource:?}" "${medExample:?}" "${renders:?}"

# BIRD 3 creates the built-in table on first use
jq -r '.documents.late.text' "$renders" > master.conf
if [[ $profile == bird3 ]]; then
  expectFailure "Duplicate configuration of table master4" bird -p -c "$PWD/master.conf"
else
  bird -p -c "$PWD/master.conf"
fi

# templates skip checks that link channel options to table properties
jq -r '.documents.tables.text' "$renders" > tables.conf
sed 's/sorted on;/sorted off;/' tables.conf > unsorted.conf
expectFailure "requires sorted table" bird -p -c "$PWD/unsorted.conf"
sed 's/trie on;/trie off;/' tables.conf > plain.conf
expectFailure "with trie" bird -p -c "$PWD/plain.conf"

# these relations depend on the complete native configuration
echo 'ipv4 table backup { gc period 3601 s; };' > invalid-period.conf
expectFailure "GC period must be at most 3600 s" bird -p -c "$PWD/invalid-period.conf"
cat > inherited.conf <<'EOF'
protocol device links {}
template bgp base_peer { ipv4 { import table on; }; }
template bgp overlay_peer from base_peer {
  ipv4 { import table off; import keep filtered off; };
}
EOF
if [[ $profile == bird3 ]]; then
  jq -e '(.scopes.table[] | select(.name == "cork-threshold") | .review | contains("32768 and 98304")) and
         (.scopes["bgp.channel"][] | select(.name == "import-table") | .review | contains("inherited"))' "$out/schema.json"
  expectFailure "Import keep filtered is implied" bird -p -c "$PWD/inherited.conf"
  cat > retained.conf <<'EOF'
router id 192.0.2.10;
protocol device links {}
template bgp base_peer { ipv4 { import table on; export in 192.0.2.0/24 none; }; }
protocol bgp transit4 from base_peer {
  local as 64512;
  neighbor 192.0.2.11 as 64513;
  ipv4 { import all; import table off; export all; };
}
EOF
  test "$(bird-observe retained.conf transit4 --policy)" = "all 192.0.2.0/24 0 3"
  echo 'protocol device links {} define LOW = 100; ipv4 table backup { cork threshold LOW 100; };' > equal.conf
  bird -p -c "$PWD/equal.conf"
  sed 's/LOW 100/LOW 99/' equal.conf > reversed.conf
  expectFailure "Cork low threshold" bird -p -c "$PWD/reversed.conf"
else
  bird -p -c "$PWD/inherited.conf"
fi

# disabling a compiled protocol must change discovery even with its grammar present
test -s "$staticSource/proto/bgp/config.Y"
polyglot inventory --host "$profile" --source "$staticSource" > static.json
jq -e '(.features | index("bgp") == null) and
       any(.entries[]; .scope == "config") and
       all(.entries[]; .scope != "config" or (.name | startswith("bgp_proto ") | not))
' static.json
polyglot generate --host bird --source "$staticSource" --target nixos --out static-module
test ! -e static-module/resolve.nix
jq -e '(.scopes | has("static") and (has("bgp") | not)) and
       (.grammar.rules | has("bgp_proto") | not) and
       (.program.attributes | has("bgp_med") | not) and
       all(.source.files | keys[]; startswith("proto/bgp/") | not)
' static-module/schema.json
cat > static-values.json <<'EOF'
{"scope":"root","items":[
  {"form":"root.router-id","args":{"value":"192.0.2.10"}},
  {"form":"root.protocol-static","args":{"name":"routes","body":[
    {"form":"static.ipv4","args":{"value":[]}}
  ]}}
]}
EOF
polyglot render --schema static-module/schema.json --values static-values.json > static.conf
bird -p -c "$PWD/static.conf"
expectFailure "unknown attribute" polyglot render --schema static-module/schema.json --values "$medExample"

# count each named rule once, including same-line alternatives
rules=$(grep -Ec '<lhs>[A-Za-z_]' obj/conf/cf-parse.xml)
jq -e --argjson rules "$rules" --rawfile grammar obj/conf/cf-parse.y '
  ($grammar | split("\n")) as $lines |
  (.features | index("bgp") != null) and
  ([.entries[] | select(.kind == "production")] | length) == $rules and
  all(.entries[] | select(.kind == "production" and (.name | startswith("KEYWORD -> ")));
    (.name | ltrimstr("KEYWORD -> ")) as $token |
    all(.origins[]; .path == "obj/conf/cf-parse.y" and
      ($lines[.line - 1][.column - 1:] | startswith($token))))
' "$out/evidence.json"
jq -e --argjson rules "$rules" '
  # the declaration sequence implements config and both conf_entries productions
  .grammar.rules as $all |
  ($all | to_entries | map(select(.key | endswith(".item") | not) | .value | length) | add) + 3 + (.excluded | length) == $rules and
  all($all | keys[] | select(endswith(".item")); . as $item |
      ($item | rtrimstr(".item")) as $base |
      $all[$item] == ($all[$base] | map(select(.symbols[0] == $base) | .symbols = .symbols[1:] | if has("tag") then .tag |= ltrimstr($base + " ") else . end))) and
  .grammar.tokens.ROUTER == "router" and .grammar.tokens["$@"] == "" and
  (.grammar.tokens.ENUM_TOKEN.choices | length > 0) and
  (.grammar.tokens.CF_SYM_METHOD_ARGS.choices | index("add") != null)
' "$out/schema.json"
jq -e '
  (.options["bgp.password"].trace.local.notice | contains("Nix store")) and
  (.options["bgp.channel.ignore-otc"].docs.text | contains("accept routes with offending") and contains("Do not set this option")) and
  .options["bgp.channel.next-hop-self"].args[0].alternatives == ["ibgp","ebgp"] and
  .options["bgp.channel.long-lived-stale-time"].args[0].ranges == [[0,16777215]] and
  .options["bgp.flow.validate"].args[0].kind == "boolean" and
  .options["bgp.channel.igp-table-ipv4"].args[0].targets == ["root.table-ipv4"] and
  .options["static.igp-table-ipv6"].args[0].targets == ["root.table-ipv6"] and
  (.options | has("bgp.channel.validate") or has("bgp.flow.igp-table-ipv6") or has("bgp.flow.igp-table-ipv4") | not) and
  .options["bgp.hold-time"].args[0].ranges == [[0,0],[3,65535]] and
  .options["bgp.send-hold-time"].args[0].ranges == [[0,2147483647]] and
  .options["bgp.allow-local-as"].args[0].ranges == [[0,2147483646]] and
  .options["bgp.error-wait-time"].origins[0].path == "proto/bgp/config.Y" and
  .options["root.function"].origins[0].path == "filter/config.Y" and
  .options["root.template-bgp"].origins[0].path == "proto/bgp/config.Y" and
  all(.options[] | select(.scope == "root" and (.name | test("^(anonymous-)?(template|protocol)-")));
    (.origins[0].path | endswith(".Y"))) and
  .program.attributes.bgp_med == {optional:true, writable:true} and
  .options["bgp.disabled"].assigns == "disabled" and
  .options["bgp.disabled"].docs.relation == "direct" and
  (.coverage.bgp | .missing == 0 and (.direct + .enclosing == .forms)) and
  ([.options[] | select(.scope == "bgp" and .docs.relation == "enclosing")
     | select(all(.args[]; .kind != "block" and .kind != "syntax")) | .name] | sort)
  == ["direct","disable-rx"]
    + (if .options["bgp.restart-time"] then ["restart-time"] else [] end) + ["start-delay-time"]
' "$out/docs/options.json"
jq -e '
  .trace["root.declarations"].verification.syntax == "Derivation.render_spec" and
  .trace["root.declarations"].verification.pruning == "Pruning.trim_exact" and
  all(.alternatives[] | select(.scope == "config" and (.facts.rhs | index("INVALID_TOKEN") == null));
    .facts.projection.status == "constructor" and
    (.facts.projection.forms | index("root.declarations") != null)) and
  any(.trace["bgp.local-as"].nixos.paths[]; . == ["services","bird","settings","protocol","bgp","<name>","local","as"]) and
  any(.trace["bgp.local-as"].nixos.paths[]; . == ["services","bird","settings","template","bgp","<name>","local","as"]) and
  (.trace["bgp.neighbor"].reason | contains("IPv4") and contains("Integer literals")) and
  .trace["bgp.hold-time"].access == "restricted" and
  .trace["bgp.hold-time"].typedness.value == "range_or_reference" and
  .trace["root.function"].verification.template == "Template.complete_spec"
' "$out/inventory.json"
# every protocol offers each setting of the shared grammar rule
jq -e '
  .scopes as $scopes |
  [.grammar.rules.proto_item[].symbols | select(length > 0)
    | map(select(test("^[A-Z]+$")) | ascii_downcase) | join("-")] as $shared |
  ($shared | length >= 8) and
  all([.scopes.root[] | select(.name | startswith("template-")) | .args[] | select(.name == "body").scope] | unique[];
    [$scopes[.][].name] as $names | $shared - $names == [])
' "$out/schema.json"
# require the definition only when the schema offers symbolic numbers
jq 'del(.scopes.root[] | select(.name == "define"))' "$out/schema.json" > missing.json
expectFailure 'missing BIRD scheduler input root.define' polyglot inspect --schema missing.json
jq '.scopes |= with_entries(if .key | startswith("duration") then . else
  (.value[].args[] | select(.kind == "integer_expr") | .kind) = "integer" end)' missing.json > durations.json
expectFailure 'missing BIRD scheduler input root.define' polyglot inspect --schema durations.json
jq '(.scopes[][].args[] | select(.kind == "integer_expr") | .kind) = "integer"' missing.json > literal.json
polyglot diff literal.json "$out/schema.json" > additions.json
jq -e 'any(.added[]; .kind == "form" and .scope == "root" and .name == "define")' additions.json

jq '(.scopes.root[] | select(.name == "router-id") | .args[0]) =
  {name:"value", kind:"integer_expr", ranges:[[0, 65535]]}' "$out/schema.json" > symbolic.json
expectFailure 'unsupported BIRD integer reference in root.router-id' polyglot inspect --schema symbolic.json

invalidPlan() {
  jq "$1" "${3:-$out/schema.json}" > invalid.json
  expectFailure "$2" polyglot generate --schema invalid.json --target nix --out "$TMPDIR/invalid"
}
invalidPlan 'del(.identifier)' 'missing identifier syntax'
invalidPlan '(.scopes.root[] | select(.name == "function")) |=
  (.args += [{name:"__functor",kind:"word"}] | .emit += [{arg:"__functor"}])' 'reserved Nix application field'
invalidPlan '(.scopes.root[] | select(.name == "syntax-filter")) |=
  (.args = [.args[0],{name:"value",kind:"syntax",start:"filter_body"}] | .emit = ["filter ",{arg:"name"}," ",{arg:"value"}])' \
  'unexpected BIRD scheduler slot syntax-filter.exec'
invalidPlan '.identifier.quote = "xx"' 'invalid identifier delimiter'
invalidPlan '.program.operators.outPath = .program.operators.plus' 'reserved Nix operator'
invalidPlan '(.scopes.static[] | select(.name == "ipv4")).args[0].scope = "device"' \
  'unexpected BIRD channel static.ipv4' static-module/schema.json
invalidPlan '(.scopes.static[] | select(.name == "ipv4")).cardinality = "many"' \
  'single BIRD setting at static.ipv4' static-module/schema.json
invalidPlan '.scopes.root += [(.scopes.root[] | select(.name == "anonymous-protocol-device") | .name = "anonymous-protocol-bgp")]' \
  'missing BIRD scheduler input root.protocol-bgp' static-module/schema.json
invalidPlan '.scopes.root |= sort_by(.name != "protocol-bgp")' 'invalid BIRD declaration order'
invalidPlan '(.scopes.bgp[] | select(.name == "ipv6")).args[0].scope = "channel"' 'unexpected BIRD channel bgp.ipv6'
invalidPlan 'del(.scopes.channel[] | select(.name == "table"))' 'missing BIRD scheduler input channel.table'
invalidPlan '(.scopes.root[] | select(.name | endswith("-ospfv2")).args[] | select(.name == "body")).scope = "rip"' \
  'unexpected BIRD protocol body for ospfv2'
invalidPlan '(.scopes.bgp[] | select(.name == "ipv6")).cardinality = "many"' 'single BIRD setting at bgp.ipv6'
invalidPlan '(.scopes.root[] | select(.name == "protocol-bgp")) |=
  (.args += [{name:"updates",kind:"word"}] | .emit += [{arg:"updates"}])' 'Nix option collision'
invalidPlan '(.scopes.pipe[] | select(.name == "peer-table") | .args[0].targets) = ["root.define"]' \
  'unsupported BIRD symbol reference'
invalidPlan '(.scopes.bgp[] | select(.name == "neighbor") | .args[0]) +=
  {kind:"symbol",targets:["root.define"]}' 'unsupported BIRD symbol reference'

# a saved schema can still render after losing a premise of the query
jq -e '.root.resolve == "bgp"' "$out/nix.json"
echo '{"scope":"root","items":[]}' > empty.json
withoutQuery() {
  local generated="$TMPDIR/$1"
  jq "$2" "$out/schema.json" > changed.json
  polyglot generate --schema changed.json --target nix --out "$generated"
  test ! -e "$generated/resolve.nix"
  jq -e '.root | has("resolve") | not' "$generated/nix.json"
  expectFailure 'unsupported BIRD peer query schema' polyglot resolve --schema changed.json --values empty.json
}
withoutQuery assignment '(.scopes.bgp[] | select(.name == "disabled")).assigns = "other"'
polyglot inspect --schema "$out/schema.json" > before.json
polyglot inspect --schema changed.json > after.json
polyglot diff before.json after.json | jq -e '
  any(.changed[]; .kind == "inspection" and .before.facts.nix.root.resolve == "bgp"
    and (.after.facts.nix.root | has("resolve") | not))
'
withoutQuery statements '(.scopes.bgp[] | select(.name == "statements")).assigns = "other"'
withoutQuery switch '(.scopes.bgp[] | select(.name == "disabled")).args[0] += {yes:"off",no:"on"}'
withoutQuery spelling '(.scopes.bgp[] | select(.name == "disabled")).emit[0] = "passive "'
withoutQuery neighbor '(.scopes.bgp[] | select(.name == "neighbor")).args[1].optional.prefix = " as "'
withoutQuery unexpected '(.scopes.bgp[] | select(.name == "passive")).assigns = "disabled"'
withoutQuery channel '(.scopes.bgp[] | select(.name == "ipv4")).emit[0] = "disabled on; ipv4 "'
withoutQuery neutral '(.scopes.bgp[] | select(.name == "passive")).emit[0] = "disabled "'
withoutQuery timer '(.scopes.bgp[] | select(.name == "error-wait-time")).emit[0] = "hold time "'
withoutQuery remote '(.scopes.bgp[] | select(.name == "passive")).assigns = "remote_as"'
withoutQuery template '(.scopes.root[] | select(.name == "protocol-bgp")).emit[0] = "template bgp"'
withoutQuery parent '(.scopes.root[] | select(.name == "anonymous-template-bgp")).args[0].optional.prefix = " "'
withoutQuery constant '(.scopes.root[] | select(.name == "define")).emit[4] = " + 1;"'
withoutQuery term '(.scopes.root[] | select(.name == "syntax-define")).emit[4] = " + 1;"'
withoutQuery command '.scopes.instruction[0].emit += [" reject;"]'
withoutQuery global '(.scopes.root[] | select(.name == "global-log")).emit[0] = "protocol"'
withoutQuery times '(.scopes["duration.microseconds"][] | select(.name == "ms")) |=
  (.name = "fortnights" | .emit[1] = " fortnights")'
withoutQuery envelope '(.scopes.root[] | select(.name == "global-log")).args[0].start = "conf"'
withoutQuery hidden '(.scopes.root[] | select(.name == "global-log")) |=
  (.name = "global-protocol-bgp-from" |
   .args = [{name:"parent",kind:"syntax",start:"symbol_known"}, {name:"options",kind:"syntax",start:"bgp_channel_opt_list"}] |
   .emit = ["protocol"," ","bgp"," ","from"," ",{arg:"parent"}," ",{arg:"options"}])'
invalidPlan '(.scopes.bgp[] | select(.name == "neighbor")).cardinality = "many"' \
  'expected a single BIRD setting at bgp.neighbor'
expectFailure 'unsupported BIRD peer query schema' polyglot resolve --schema invalid.json --values empty.json

jq '(.scopes.policy[] | select(.name == "filter")).args[0].targets = ["root.function"]' "$out/schema.json" > wrong-reference.json
expectFailure 'unsupported BIRD symbol reference' polyglot generate --schema wrong-reference.json --target nix --out "$TMPDIR/bad"
jq -r '.documents.lexical.text' "$renders" > lexical.conf
bird -p -c "$PWD/lexical.conf"
bird-observe "$PWD/lexical.conf" check_present | grep -Fx -- '- F_ACCEPT -'
jq '.documents.lexical.document | .items |= (.[0:3] + (.[3:] | reverse))' "$renders" > reordered.json
expectFailure 'uses shadowed BIRD keyword defined' polyglot render --schema "$out/schema.json" --values reordered.json
jq '.documents.conditional.document' "$renders" > conditional.json
polyglot inspect --schema "$out/schema.json" --values conditional.json | jq -e '
  INDEX(.programs[]; .identifiers.name) as $p |
  ($p | keys) == ["check_local","is_allowed","is_customer","prefer_customer","reject_transit"] and
  $p.is_customer.parameters == ["class_name"] and $p.is_customer.locals == ["selected"] and
  $p.is_allowed.parameters == ["true"] and $p.check_local.locals == ["true"] and
  all(.programs[]; .effects == {state:"unknown", reason:"syntax"})
'
jq '(.items[] | select(.args.name == "is_allowed").args.exec[0].args.value[][0]) =
  {constant:[{TRUE:[]}]}' conditional.json > shadowed.json
expectFailure 'uses shadowed BIRD keyword true' polyglot render --schema "$out/schema.json" --values shadowed.json
jq '(.items[] | select(.args.name == "is_allowed").args) |= (.vars = .args)' conditional.json > duplicate.json
expectFailure 'repeats local true' polyglot render --schema "$out/schema.json" --values duplicate.json
jq '.items = [{form:"root.define",args:{name:"accept",value:2}},
              {form:"root.filter",args:{name:"check_exit",exec:["accept"]}}]' conditional.json > exit.json
expectFailure 'uses shadowed BIRD keyword accept' polyglot render --schema "$out/schema.json" --values exit.json
polyglot inspect --schema "$out/schema.json" --values "$medExample" > effects.json
jq -e '
  .programs[0].effects.direct as $fn | .programs[1].effects.direct as $filter |
  $fn[0].write.local == "total_med" and
  $fn[1].accesses == [{read:{local:"total_med"}},{read:{attribute:"bgp_med"},optional:true}] and
  $fn[2].return == "int" and
  $filter[0] == {accesses:[{call:"adjusted_med"}],write:{attribute:"bgp_med"}} and
  $filter[1].decision == "accept"
' effects.json
rejectReplacement filter/f-inst.c 'v1.val.i / v2.val.i' 'v2.val.i / v1.val.i' \
  "filter/f-inst.c section INST(FI_DIVIDE"

if [[ $profile == bird3 ]]; then
  cp proto/bgp/bgp.c "$TMPDIR/bgp.c"
  sed -i '/bgp_register_attrs();/d' proto/bgp/bgp.c
  expectRejection "proto/bgp/bgp.c section void bgp_build(void)"
  mv "$TMPDIR/bgp.c" proto/bgp/bgp.c
fi
rejectReplacement proto/bgp/packets.c '.no_igp = 1,' '.no_igp = 0,' 'unknown BGP channel capabilities'
rejectReplacement proto/bgp/bgp.h 'BGP_AF( BGP_AFI_IPV4, BGP_SAFI_FLOW )' \
  'BGP_AF( BGP_AFI_IPV4, BGP_SAFI_UNICAST )' 'duplicate BGP family code'
# published ranges follow storage, guards and conversions
expectRange() {
  polyglot inspect --host "$profile" --source . |
    jq -e --arg form "$1" --argjson range "$2" '.trace[$form].args[0].ranges == $range'
}
rangeAfter() {
  local files=("$1")
  if [[ $1 == *.Y ]]; then files+=(obj/conf/cf-parse.y); fi
  substituteInPlace "${files[@]}" --replace-fail "$2" "$3"
  expectRange "$4" "$5"
  substituteInPlace "${files[@]}" --replace-fail "$3" "$2"
}
rangeAfter proto/bgp/bgp.h 'u32 cost;' 'u16 cost;' bgp.channel.cost '[[1,65535]]'
rangeAfter proto/bgp/bgp.h 'u32 default_med;' 'u8 default_med;' bgp.default-bgp_med '[[0,255]]'
rangeAfter proto/bgp/bgp.h 'u32 local_as, remote_as;' 'u16 local_as, remote_as;' bgp.local-as '[[0,65535]]'
rangeAfter proto/bgp/bgp.h 'int send_hold_time;' 'uint send_hold_time;' bgp.send-hold-time '[[0,4294967295]]'
rangeAfter proto/bgp/config.Y '$4<3' '4>$4' bgp.hold-time '[[0,0],[4,65535]]'
rangeAfter nest/protocol.h 'u16 preference;' 'u8 preference;' channel.preference '[[0,255]]'
rangeAfter conf/confbase.Y 'if (val > 0xFFFF)' 'if (val > 31)' channel.preference '[[0,31]]'
rangeAfter nest/route.h 'uint gc_threshold;' 'u16 gc_threshold;' table.gc-threshold '[[0,65535]]'
rangeAfter conf/conf.h 'int cli_debug;' 'u8 cli_debug;' root.global-debug-commands '[[0,255]]'
rangeAfter sysdep/config.h 'typedef uint16_t u16;' 'typedef uint8_t u16;' rpki.port '[[0,255]]'
rangeAfter lib/birdlib.h $'(btime) 1000\n' $'(btime) 100\n' duration.gc.ms '[[1,36000000]]'
rejectReplacement proto/bgp/bgp.c '.copy_config =' '.no_copy_config =' \
  "missing BGP configuration copy callback"
rejectReplacement proto/bgp/bgp.c 'bgp_copy_config,' 'other_copy_config,' \
  "unknown BGP configuration copy callback"
rejectReplacement sysdep/cf/linux.h '#define CONFIG_IP6_SADR_KERNEL' $'#if 0\n#define CONFIG_IP6_SADR_KERNEL\n#endif' \
  'conditional kernel channel'
rejectReplacement lib/strtoul.c 'i<=(64/4)' 'i<=(32/4)' \
  "lib/strtoul.c section bstrtoul16"
rejectReplacement conf/cf-lex.l 'quoted_buffer.size = QUOTED_BUFFER_SIZE;' \
  'quoted_buffer.size = QUOTED_BUFFER_SIZE / 2;' 'section static char quoted_buffer_data'
rejectReplacement conf/cf-lex.l '<APOSTROPHED>{ALNUM}|[-]|[.:]' '<APOSTROPHED>{ALNUM}|[-]' "section [']"
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '\! return NEQ;' 'ambiguous BIRD punctuation'
rejectReplacement conf/cf-lex.l 'return ELSECOL;' 'return DDOT;' 'ambiguous'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '\@ return INVALID_TOKEN;' 'reserved terminal'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' $' /*\n\\!\\= return NEQ;\n */' 'spelling for NEQ'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '\@ return NEQ;' 'ambiguous BIRD punctuation'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '\/\* return NEQ;' 'duplicate BIRD lexer pattern'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '"->" return NEQ;' 'unsupported BIRD pattern'
rejectReplacement conf/cf-lex.l 'if (check_eof()) return END;' 'return 0;' 'reserved terminal'
rejectReplacement conf/cf-lex.l '\!\= return NEQ;' '\@\@ return END;' 'reserved terminal'
rejectReplacement conf/cf-lex.l '\-\> return IMP;' '\-\< return IMP;' 'function return arrow'
rejectReplacement obj/filter/inst-gen.c 'f_register_method(T_NET, "type", method);' \
  $'/*\nf_register_method(T_NET, "type", method);\n*/' 'missing method registration'
rejectReplacement proto/bmp/bmp.h '#define MIB_II_STR_LEN 255' '#define MIB_II_STR_LEN 0100' 'MIB_II_STR_LEN'
rejectReplacement nest/iface.c 'strncpy(i->name, name, sizeof(i->name)-1);' \
  $'/*\nstrncpy(i->name, name, sizeof(i->name)-1);\n*/\nstrncpy(i->name, name, 12);' 'section strncpy'
rejectAction() {
  local files=("$1" obj/conf/cf-parse.y)
  local replacement=${4:-'unknown_assignment();'}
  substituteInPlace "${files[@]}" --replace-fail "$2" "$replacement"
  expectRejection "$3"
  substituteInPlace "${files[@]}" --replace-fail "$replacement" "$2"
}
if [[ $profile == bird3 ]]; then
  rejectAction nest/config.Y 'this_table->cork_threshold.low = $3;' 'unexpected channel action' 'this_table->cork_threshold.low = $4;'
  rejectAction filter/config.Y 'new_config->filter_vstk = $3;' 'unexpected global action for conf' 'new_config->filter_vstk = $4;'
  rangeAfter sysdep/unix/config.Y 'if ($2 < 1) cf_error("Number of threads' \
    'if (!$2) cf_error("Number of threads' root.global-threads '[[1,2147483647]]'
fi
# an effect outside the model leaves a grammar tree without a bound
treeAfter() {
  local files=("$1")
  if [[ $1 == *.Y ]]; then files+=(obj/conf/cf-parse.y); fi
  substituteInPlace "${files[@]}" --replace-fail "$2" "$3"
  polyglot inspect --host "$profile" --source . |
    jq -e --arg form "$4" '.trace[$form].args[0] | (.start // "" | test("^(expr|text)")) and (has("ranges") | not)'
  substituteInPlace "${files[@]}" --replace-fail "$3" "$2"
}
treeAfter sysdep/unix/config.Y '($3 + 999999) TO_S' '($3 & 255)' root.global-watchdog-timeout
treeAfter nest/config.Y '$3 > 3600 S_' '$3 > 5000 S_' table.gc-period
treeAfter nest/config.Y 'new_config->cli_debug = $3;' 'new_config->cli_debug = $3; changed($3);' root.global-debug-commands
treeAfter conf/conf.h 'int cli_debug;' $'\n#if 0\nint cli_debug;\n#else\nunsigned char cli_debug;\n#endif\n' root.global-debug-commands
preference='this_channel->preference = $2; check_u16($2);'
treeAfter nest/config.Y "$preference" "\$2 = 0; $preference" channel.preference
treeAfter nest/config.Y "$preference" "$preference this_channel->preference = 99;" channel.preference
rangeAfter nest/config.Y "$preference" 'this_channel->preference = $2;' channel.preference '[[0,65535]]'
treeAfter proto/bmp/config.Y 'BMP_CFG->sys_name = $4;' 'BMP_CFG->sys_name = trim($4);' bmp.system-name
treeAfter nest/config.Y 'this_proto->vrf = if_get_by_name($2);' 'this_proto->vrf = if_find($2);' bgp.vrf
treeAfter proto/bgp/config.Y 'BGP_CFG->dynamic_name = $4;' 'BGP_CFG->dynamic_name = trim($4);' bgp.dynamic-name
# an action that writes a queried field in another way leaves no peer fact
hiddenAfter() {
  local files=("$1" obj/conf/cf-parse.y)
  substituteInPlace "${files[@]}" --replace-fail "$2" "$3"
  polyglot inspect --host "$profile" --source . |
    jq -e --arg form "$4" '.trace[$form] | has("args") and (has("assigns") | not)'
  substituteInPlace "${files[@]}" --replace-fail "$3" "$2"
}
hiddenAfter nest/config.Y 'this_proto->disabled = $2;' 'this_proto->disabled = !$2;' bgp.disabled
hiddenAfter proto/bgp/config.Y 'BGP_CFG->connect_delay_time = $5;' 'BGP_CFG->connect_delay_time = $5 * 60;' bgp.connect-delay-time
hiddenAfter proto/bgp/config.Y 'BGP_CFG->passive = $3;' \
  'BGP_CFG->passive = $3; if ($3) BGP_CFG->connect_delay_time = 0;' bgp.passive
rejectAction proto/bgp/config.Y 'BGP_CFG->remote_port = $3;' 'stale BIRD action for bgp_nbr_opts' 'BGP_CFG->remote_port = $3 + 1;'
rejectAction proto/bgp/config.Y 'BGP_CC->afi = $1;' 'unknown channel lookup'
rejectAction proto/bgp/config.Y 'BGP_CC->mandatory = $2;' 'unexpected peer access' 'this_proto->disabled = !!$2;'
rejectAction filter/config.Y 'tmp->next = dummy->arg_list;' 'unexpected BIRD actions for function_def'
rejectAction filter/config.Y '$2->filter = f;' 'unexpected BIRD actions for filter_def'
rejectAction filter/config.Y 'cmd_var: var | cmd ;' 'unexpected BIRD action for cmd_var' 'cmd_var: var | cmd { $$ = NULL; } ;'
if grep -qx 'f_parse_init(void)' filter/config.Y; then
  rejectReplacement obj/conf/cf-parse.y $'this_for_scope = NULL;\n  f_method_scope_pos = -1;' \
    'this_for_scope = reset;' 'section f_parse_init'
fi
cp conf/cf-lex.l "$TMPDIR/scanner"
sed -i '/^#define QUOTED_BUFFER_SIZE /s/4096/1024/' conf/cf-lex.l
polyglot inspect --host "$profile" --source . | jq -e '
  (.grammar.tokens.TEXT.pattern | contains("{0,1023}")) and
  .trace["device.description"].args[0].length.max == 1023 and
  .trace["bgp.interface"].args[0].length.max == 15
'
mv "$TMPDIR/scanner" conf/cf-lex.l
rejectReplacement lib/ip.h '#define ipa_nonzero(x) ip6_nonzero(x)' '#define ipa_nonzero(x) ipa_nonzero2(x)' \
  "lib/ip.h section #define ipa_nonzero"
rejectReplacement nest/rt-table.c '"master4"' '"primary4"' \
  "nest/rt-table.c section"

rejectReplacement proto/bgp/bgp.c 'internal ? 64 : 0' 'internal ? 32 : 0' \
  "proto/bgp/bgp.c section if (!cf->remote_as"

rejectReplacement nest/proto.c 'dest->protocol != src->protocol' 'dest->protocol == src->protocol' \
  "nest/proto.c section proto_copy_config"

substituteInPlace proto/bgp/bgp.h --replace-fail 'int send_hold_time;' 'uint send_hold_time;'
polyglot inventory --host "$profile" --source . > changed.json
polyglot diff "$out/evidence.json" changed.json > changes.json
jq -e '(.changed | map(.name)) == ["proto/bgp/bgp.h"]' changes.json
substituteInPlace proto/bgp/bgp.h --replace-fail 'uint send_hold_time;' 'int send_hold_time;'

rejectReplacement proto/bgp/config.Y 'bgp_proto:' 'previous_bgp_proto:' \
  "does not match the assembled bgp_proto ->"

# a new production acquires a field and documentation without a recipe case
files=(proto/bgp/config.Y obj/conf/cf-parse.y)
passive="bgp_proto PASSIVE bool ';' { BGP_CFG->passive = \$3; }"
extended="$passive | bgp_proto ENABLE PASSIVE bool ';' { BGP_CFG->passive = \$4; }"
substituteInPlace "${files[@]}" --replace-fail "$passive" "$extended"
cp obj/conf/cf-parse.xml "$TMPDIR/original.xml"
bison --xml=obj/conf/cf-parse.xml --output=obj/conf/cf-parse.c obj/conf/cf-parse.y
polyglot generate --host "$profile" --source . --target docs --out "$TMPDIR/extended"
jq -e '
  .options["bgp.enable-passive"] |
  .args[0].kind == "boolean" and .docs.relation == "enclosing" and
  any(.trace.nixos.paths[]; . == ["services","bird","settings","protocol","bgp","<name>","enable-passive"])
' "$TMPDIR/extended/options.json"
mv "$TMPDIR/original.xml" obj/conf/cf-parse.xml
substituteInPlace "${files[@]}" --replace-fail "$extended" "$passive"

# edit both the assembly and its source without changing the Bison report
substituteInPlace "${files[@]}" --replace-fail 'rr_client = $4;' 'rs_client = $4;'
polyglot inspect --host "$profile" --source . > redirected.json
polyglot diff "$out/inventory.json" redirected.json > changes.json
jq -e 'any(.changed[]; .name == "rr-client" and .before.facts.assigns == "rr_client"
  and .after.facts.assigns == "rs_client")' changes.json
sed -i '/RR CLIENT bool/s/rs_client = /rr_client = /' "${files[@]}"
substituteInPlace "${files[@]}" --replace-fail '$4<3' '$4<4'
expectRange bgp.hold-time '[[0,0],[4,65535]]'
polyglot inventory --host "$profile" --source . > changed.json
polyglot diff "$out/evidence.json" changed.json > changes.json
jq -e '
  .added == [] and .removed == [] and (.changed | length == 1) and
  (.changed[0].name | startswith("bgp_proto -> bgp_proto HOLD TIME ")) and
  (.changed[0] | .before.facts.actions != .after.facts.actions)
' changes.json
substituteInPlace "${files[@]}" --replace-fail '$4<4' '$4<3' \
  --replace-fail 'error_delay_time_min = $5; BGP_CFG->error_delay_time_max = $7' \
                 'error_delay_time_min = $7; BGP_CFG->error_delay_time_max = $5'
polyglot inspect --host "$profile" --source . |
  jq -e '.trace["bgp.error-wait-time"].args | map(.name) == ["value", "value2"]'

sed -i '/{ "hold", HOLD },/d' obj/conf/keywords.h
expectFailure HOLD polyglot inventory --host "$profile" --source .
