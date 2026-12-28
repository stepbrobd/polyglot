{ lib }:
let
  args = fields: { args = fields; };
  line = name: fields: { inherit name; args = fields; };
  respond = line "respond" [ "204" ];
  options = {
    abort = { };
    acme_server = { };
    basic_auth = { };
    basicauth = { };
    bind = args [ "127.0.0.1" ];
    copy_response = { };
    copy_response_headers = { };
    directive = args [ "unix" ] // { name = "sigsci"; };
    encode = args [ "gzip" ];
    error = args [ "404" ];
    file_server = { };
    forward_auth = args [ "127.0.0.1:8081" ] // { block = [ (line "uri" [ "/session" ]) ]; };
    fs = "@disk";
    handle.block = [ respond ];
    handle_errors.block = [ respond ];
    handle_path = args [ "/service/*" ] // { block = [ respond ]; };
    header = args [ "X-Role" "edge" ];
    import = args [ "status" ];
    intercept.block = [ (line "replace_status" [ "202" ]) ];
    invoke = "status";
    log = { };
    log_append = args [ "path" "{path}" ];
    log_level = args [ "INFO" ];
    log_name = args [ "requests" ];
    log_skip = { };
    map = args [ "{host}" "{tenant}" ] // { block = [ (line "default" [ "public" ]) ]; };
    method = "POST";
    metrics = { };
    php_fastcgi = args [ "127.0.0.1:9000" ];
    push = args [ "/style.css" ];
    redir = args [ "/new" "302" ];
    request_body.block = [ (line "max_size" [ "1MB" ]) ];
    request_header = args [ "X-Mode" "proxy" ];
    respond = args [ "200" ];
    reverse_proxy = args [ "127.0.0.1:8080" ];
    rewrite = args [ "*" "/v1/{%path}{?query}" ];
    root = args [ "*" "/srv" ];
    route = [{ respond.args = [ "204" ]; }];
    skip_log = { };
    templates = { };
    timeouts.block = [ (line "read_timeout" [ "3s" ]) ];
    tls = args [ "internal" ];
    tracing = { };
    try_files = args [ "{path}" "/index.html" ];
    uri = args [ "strip_prefix" "/api" ];
    vars = args [ "name" "test" ];
  };
in
lib.mapAttrs
  (name: value:
  { site.":8881" = [{ ${name} = value; }]; }
  // lib.optionalAttrs (name == "import") { snippet.status = [ "respond 204" ]; }
    // lib.optionalAttrs (name == "invoke") { route.status = [{ method = "POST"; } { respond.args = [ "204" ]; }]; })
  options
