# A gateway for several services. Each site imports the snippets it needs, and modules of
# other services can still add their own `virtualHosts` that import them.
{ lib, ... }:
let
  import = name: { import.args = [ name ]; };
  line = name: args: { inherit name args; };
  block = name: args: block: { inherit name args block; };

  # one entry per service behind a login
  protected = {
    "grafana.example.test" = "127.0.0.1:3000";
    "files.example.test" = "unix//run/files/http.sock";
  };
in
{
  services.caddy = {
    settings = {
      global = {
        admin.args = [ "unix//run/caddy/admin.sock" ];
        email = "hostmaster@example.test";
        grace_period = "10s";
        servers = [{
          block = [
            (line "strict_sni_host" [ "on" ])
            (block "timeouts" [ ] [ (line "read_header" [ "10s" ]) (line "idle" [ "2m" ]) ])
          ];
        }];
        log = [{ args = [ "default" ]; block = [ (line "level" [ "WARN" ]) (line "format" [ "json" ]) ]; }];
      };

      snippet = {
        base = [
          { encode.args = [ "zstd" "gzip" ]; }
          {
            header.block = [
              (line ">Strict-Transport-Security" [ ''"max-age=31536000; includeSubDomains"'' ])
              (line "?Referrer-Policy" [ "strict-origin-when-cross-origin" ])
              (line "?Reporting-Endpoints" [ ''`csp="https://reports.example.test/csp"`'' ])
              { name = "-Server"; }
            ];
          }
        ];
        # `import login staff` admits one group
        login = [
          {
            forward_auth = {
              args = [ "127.0.0.1:9091" ];
              block = [
                (line "uri" [ "/verify?group={args[0]}" ])
                (line "copy_headers" [ "Remote-User" "Remote-Groups" ])
              ];
            };
          }
        ];
      };

      route.health = [{ method = "GET"; } { respond.args = [ ''"ok"'' "200" ]; }];

      site = {
        "example.test" = [
          (import "base")
          { matcher = { name = "static"; args = [ "path" "/assets/*" "/favicon.ico" ]; }; }
          { matcher = { name = "socket"; block = [ (line "header" [ "Connection" "*Upgrade*" ]) (line "header" [ "Upgrade" "websocket" ]) ]; }; }
          { handle = { args = [ "/healthz" ]; block = [ (line "invoke" [ "health" ]) ]; }; }
          { handle = { args = [ "@static" ]; block = [ (line "root" [ "*" "/srv/www" ]) { name = "file_server"; } ]; }; }
          { handle = { args = [ "@socket" ]; block = [ (line "reverse_proxy" [ "10.0.0.21:9000" ]) ]; }; }
          {
            handle.block = [
              (block "reverse_proxy" [ "10.0.0.11:8080" "10.0.0.12:8080" ] [
                (line "lb_policy" [ "cookie" "backend" ])
                (line "health_uri" [ "/healthz" ])
                (line "health_interval" [ "5s" ])
                (line "header_up" [ "X-Real-IP" "{remote_host}" ])
              ])
            ];
          }
          # native text, as in a Caddyfile
          ''
            handle_errors {
              @missing expression {err.status_code} == 404
              respond @missing "No such page" 404
              respond "{err.status_code} {err.status_text}" # } in a comment
            }
          ''
        ];
        "http://old.example.test" = [{ redir.args = [ "https://example.test{uri}" "permanent" ]; }];
      } // lib.mapAttrs
        (_: upstream: [
          (import "base")
          { import.args = [ "login" "staff" ]; }
          { reverse_proxy.args = [ upstream ]; }
        ])
        protected;
    };

    virtualHosts."metrics.example.test".extraConfig = ''
      import base
      import login operators
      metrics
    '';
  };

  # the directory of the admin socket
  systemd.services.caddy.serviceConfig.RuntimeDirectory = "caddy";
}
