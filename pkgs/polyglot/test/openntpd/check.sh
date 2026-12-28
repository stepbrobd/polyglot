# shellcheck shell=bash disable=SC2154,SC2016
jq -e '
  [.alternatives[].facts.projection.status] as $cases |
  ($cases | map(select(. == "outside")) | length) == 1 and
  all($cases[]; . == "outside" or . == "constructor")
' "$out/inventory.json"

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

rejectReplacement src/parse.y 'opts.weight = $2;' 'opts.weight = 1;' 'unexpected OpenNTPD action'
rejectReplacement src/parse.y 'p->query_addr4 = query_addr4;' 'p->query_addr4 = query_addr6;' 'unexpected OpenNTPD action'
rejectReplacement src/parse.y 'kw_cmp(const void *k, const void *e)' 'kw_cmp(const void *k, const void *entry)' 'scanner marker'
rejectReplacement src/parse.y '"sensor",' '"listen",' 'unordered keyword'
rejectReplacement src/parse.y 'v.number>' 'v.string>' 'declarations and Bison terminals disagree'

substituteInPlace src/parse.y --replace-fail '$2 > 10)' '$2 > 9)'
bison --xml=src/parse.xml --output=src/parse.c src/parse.y
polyglot generate --host openntpd --source . --target schema --out "$TMPDIR/changed"
jq -e '.scopes.server[] | select(.name == "weight") | .args[0].ranges == [[1,9]]' "$TMPDIR/changed/schema.json"
