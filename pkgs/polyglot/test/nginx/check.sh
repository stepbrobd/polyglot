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

# each claim about a second directive follows from the setter
repeats() {
  local file="$1"
  cp "$file" original.c
  substituteInPlace "$file" --replace-fail "$2" "$3"
  shift 3
  polyglot inspect --host nginx --source . > changed.json
  mv original.c "$file"
  jq -e --slurpfile changed changed.json '
    all($ARGS.positional[]; . as $form |
      $inventory[0].trace[$form].cardinality == "optional" and $changed[0].trace[$form].cardinality == "many")
  ' --slurpfile inventory "$out/inventory.json" -n --args "$@"
}
files=src/http/modules/ngx_http_try_files_module.c
repeats "$files" '"is duplicate"' 'NGX_CONF_OK' http.location.try_files
repeats "$files" '    if (tlcf->try_files) {' '    return ngx_http_try_more(cf, cmd, conf);
    if (tlcf->try_files) {' http.location.try_files
repeats src/core/ngx_conf_file.c '"is duplicate"' 'NGX_CONF_OK' \
  http.{gzip,gzip_comp_level,gzip_buffers,sendfile_max_chunk,send_timeout,default_type}
repeats src/http/modules/ngx_http_index_module.c 'ngx_array_push' 'ngx_array_replace' http.index

rejectReplacement VERSION '1.' '2.' 'Expected an nginx 1 release'
rejectReplacement "$files" 'ngx_string("try_files")' 'ngx_string("changed")' 'Stale nginx directive ngx_http_try_files_module.try_files'
rejectReplacement "$files" 'ngx_http_try_files,' 'ngx_http_changed,' 'Expected one definition of the nginx setter ngx_http_changed'
rejectReplacement src/http/modules/ngx_http_gzip_filter_module.c 'ngx_conf_set_flag_slot' 'ngx_conf_set_str_slot' 'Stale nginx setter for ngx_http_gzip_filter_module.gzip'
rejectReplacement src/core/ngx_conf_file.h 'define NGX_CONF_FLAG ' 'define NGX_CONF_CHANGED ' 'Missing nginx constant NGX_CONF_FLAG'
rejectReplacement src/core/ngx_conf_file.c 'ngx_conf_read_token(ngx_conf_t *cf)' 'ngx_conf_read_changed(ngx_conf_t *cf)' 'Missing nginx source for ngx_conf_read_token'
