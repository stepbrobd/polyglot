# shellcheck shell=bash disable=SC2154,SC2016
jq -e '
  [.alternatives[].facts.projection.status] as $cases |
  ($cases | map(select(. == "outside")) | length) == 1 and
  all($cases[]; . == "outside" or . == "constructor")
' "$out/inventory.json"

jq -e '
  all(.scopes.directive[] | select(.name != "syntax");
    (.docs.text | length > 0) and (.docs.origin.path | startswith("src/ntpd.conf.5")))
' "$out/schema.json"

while IFS= read -r name; do
  jq -j --arg name "$name" '.documents[$name].text' "$renders" > "$TMPDIR/ntpd.conf"
  for daemon in ntpd "$stock"; do
    status=0
    "$daemon" -n -f "$TMPDIR/ntpd.conf" > "$TMPDIR/log" 2>&1 || status=$?
    if [[ $name == deferred* ]]; then
      test "$status" = 1
    elif [[ $status != 0 ]] || ! grep -Fxq 'configuration OK' "$TMPDIR/log"; then
      echo "$daemon rejected $name" >&2
      cat "$TMPDIR/log" >&2
      exit 1
    fi
  done
done < <(jq -r '.documents | keys[]' "$renders")

rejectReplacement src/parse.y '%token	ERROR' $'%start main\n%token\tERROR' 'start symbol'
rejectReplacement src/parse.y 'int		correction;' 'int16_t		correction;' 'struct opts int correction;'
rejectReplacement src/ntpd.h 'u_int8_t			 weight;' 'int16_t			 weight;' 'struct ntp_peer u_int8_t weight;'
rejectReplacement src/parse.y 'memcpy(&query_addr6, &sin6, sizeof(struct sockaddr_in6))' 'memcpy(&query_addr6, &sin6, sizeof(struct sockaddr_in))' 'action for main'
rejectReplacement src/parse.y 'opts.weight = $2;' 'opts.weight = 1;' 'unexpected OpenNTPD action'
rejectReplacement src/parse.y 'p->query_addr4 = query_addr4;' 'p->query_addr4 = query_addr6;' 'unexpected OpenNTPD action'
rejectReplacement src/parse.y 'kw_cmp(const void *k, const void *e)' 'kw_cmp(const void *k, const void *entry)' 'scanner marker'
rejectReplacement src/parse.y '"sensor",' '"listen",' 'unordered keyword'
rejectReplacement src/parse.y 'v.number>' 'v.string>' 'declarations and Bison terminals disagree'

substituteInPlace src/parse.y --replace-fail 'server_opt	: weight' 'server_opt	: TRUSTED NUMBER { opts.trusted = $2; } | rtable | weight'
substituteInPlace src/parse.y --replace-fail '$2 > 10)' '$2 > 9)'
bison --xml=src/parse.xml --output=src/parse.c src/parse.y
polyglot generate --host openntpd --source . --target schema --out "$TMPDIR/changed"
jq -e '.scopes.server[] | select(.name == "weight") | .args[0].ranges == [[1,9]]' "$TMPDIR/changed/schema.json"
jq -e '
  (.scopes.server | map(.name) | sort) == ["trusted", "weight"] and
  (.grammar.rules.server_opt | map(.symbols) |
   contains([["TRUSTED", "NUMBER"], ["rtable"]]))
' "$TMPDIR/changed/schema.json"
