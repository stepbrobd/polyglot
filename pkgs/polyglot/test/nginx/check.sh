# shellcheck shell=bash disable=SC2154
# the build knows each directive, and each form has a case that nginx judged
jq -e --slurpfile registry registry.json '
  def keys: map([.scope, .name]) | sort;
  ([.entries[] | select(.kind == "directive")] | keys) ==
    ([$registry[0].modules[] | .name as $scope | .directives[] | {$scope, name}] | keys) and
  ([.entries[] | select(.kind == "module").name] | sort) == ([$registry[0].modules[].name] | sort)
' "$out/evidence.json"
jq -e --slurpfile cases "$renders" '
  (.trace | keys) == ([$cases[0].documents[] | .document | .. | objects | .form? // empty] | unique) and
  all(.alternatives[] | select(.kind == "directive"); .facts.projection.status == "constructor")
' "$out/inventory.json"
# only the event modules of other systems are missing
jq -e '.excluded | length > 0 and all(.[]; .scope == "events" and (.origin.path | startswith("src/event/modules/")))' "$out/schema.json"

# a source without the check for a duplicate gives no evidence that nginx refuses a second directive
cardinality() {
  polyglot inspect --host nginx --source . > changed.json
  jq -e --arg cardinality "$1" '.trace["http.location.try_files"].cardinality == $cardinality' changed.json
}
files=src/http/modules/ngx_http_try_files_module.c
cp "$files" original.c
cardinality optional
substituteInPlace "$files" --replace-fail '"is duplicate"' 'NGX_CONF_OK'
cardinality many
mv original.c "$files"

rejectReplacement VERSION '1.' '2.' 'Expected an nginx 1 release'
rejectReplacement "$files" 'ngx_string("try_files")' 'ngx_string("changed")' 'Stale nginx directive ngx_http_try_files_module.try_files'
rejectReplacement "$files" 'ngx_http_try_files,' 'ngx_http_changed,' 'Expected one definition of the nginx setter ngx_http_changed'
rejectReplacement src/http/modules/ngx_http_gzip_filter_module.c 'ngx_conf_set_flag_slot' 'ngx_conf_set_str_slot' 'Stale nginx setter for ngx_http_gzip_filter_module.gzip'
rejectReplacement src/core/ngx_conf_file.h 'define NGX_CONF_FLAG ' 'define NGX_CONF_CHANGED ' 'Missing nginx constant NGX_CONF_FLAG'
rejectReplacement src/core/ngx_conf_file.c 'ngx_conf_read_token(ngx_conf_t *cf)' 'ngx_conf_read_changed(ngx_conf_t *cf)' 'Missing nginx source for ngx_conf_read_token'
