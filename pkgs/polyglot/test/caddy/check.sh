# shellcheck shell=bash disable=SC2154
caddy list-modules --json > modules.json
jq -e --slurpfile modules modules.json '
  [.entries[] | select(.kind == "module").name] | sort == ($modules[0] | map(.module_name) | sort)
' "$out/evidence.json"
jq -e --slurpfile cases "$renders" '
  def callbacks($scope): [.alternatives[] | select(.kind == "callback" and .scope == $scope and .facts.projection.status == "constructor")];
  (.trace | keys) == ([$cases[0].documents[] | .document | .. | objects | .form? // empty] | unique) and
  ([.alternatives[] | select(.kind == "directive" and .facts.wrapped)] | length) == 31 and
  (callbacks("http") | map(.name) | sort) == ["fs","invoke","method","route"] and
  (callbacks("global") | length) == 16
' "$out/inventory.json"
jq -e '.directives | .basic_auth.callback == .basicauth.callback and .log_skip.callback == .skip_log.callback' registry.json

for name in global_options http_only_on_localhost handle_nested_in_route; do
  sed '1,/^----------$/d' "$fixtures/$name.caddyfiletest" > expected.json
  jq -se '.[0] == .[1]' "$name.json" expected.json
done
jq -e '.apps.http.servers.srv0.routes[0].handle ==
  [{"fs":"/disk","handler":"vars"},{"fs":"@cache","handler":"vars"},
   {"handler":"rewrite","method":"GET"},{"handler":"rewrite","method":"POST"}]' sorted.json
jq -e '.apps.http.servers.srv0.routes[0].handle[0].routes[0].handle ==
  [{"handler":"rewrite","method":"GET"},{"fs":"/disk","handler":"vars"},
   {"handler":"rewrite","method":"POST"},{"fs":"@cache","handler":"vars"}]' ordered.json
jq -e '.apps.http.servers.srv0 | .routes[0].handle[0].name == "status"
  and .named_routes.status.handle[0].routes[0].handle ==
    [{"handler":"rewrite","method":"POST"},{"handler":"static_response","status_code":204}]' directive_invoke.json
jq -e '.apps.pki.certificate_authorities | keys == ["alpha","beta"]' global_pki.json
jq -e '.apps.http.servers.srv0.routes[0].handle[0].uri ==
  "/v1/{http.request.uri.path_escaped}{http.request.uri.prefixed_query}"' directive_rewrite.json

rejectReplacement caddyconfig/caddyfile/lexer.go 'lexer struct' 'changed struct' 'Stale Caddy source'
cp registry.json original.json
jq '.directives.respond.body = .directives.method.body' original.json > registry.json
expectRejection "Stale Caddy callback for respond"
jq '.options.email.body = .options.debug.body' original.json > registry.json
expectRejection "Stale Caddy callback for email"
jq '.directives.rewrite_as = .directives.method | .directives.route.body |= .[:-1]' original.json > registry.json
polyglot inspect --host caddy --source . > changed.json
jq -e '
  .trace["directive.rewrite_as"].emit[0] == "rewrite_as * " and
  any(.alternatives[]; .name == "route" and .kind == "callback" and .facts.projection.status == "gap") and
  .trace["directive.route"].args[0].name == "args"
' changed.json
jq '.order += ["unknown"]' original.json > registry.json
expectRejection "Invalid Caddy directive order"
