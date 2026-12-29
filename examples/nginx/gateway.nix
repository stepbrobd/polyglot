# A gateway with TLS, a cache, limits and a TCP proxy. Modules of other services can still
# declare their own `virtualHosts`, which share the http block.
{ lib, pkgs, ... }:
let
  # one entry per service behind a login
  protected = {
    "grafana.example.test" = "http://127.0.0.1:3000";
    "files.example.test" = "http://unix:/run/files/http.sock";
  };

  tls = {
    listen = [ [ 443 "ssl" ] [ "[::]:443" "ssl" ] ];
    http2 = true;
    ssl_certificate = [ "/var/lib/acme/example.test/fullchain.pem" ];
    ssl_certificate_key = [ "/var/lib/acme/example.test/key.pem" ];
    add_header = [ [ "Strict-Transport-Security" "max-age=31536000; includeSubDomains" "always" ] ];
  };

  forwarded = {
    Host = "$host";
    X-Real-IP = "$remote_addr";
    X-Forwarded-For = "$proxy_add_x_forwarded_for";
    X-Forwarded-Proto = "$scheme";
    Upgrade = "$http_upgrade";
    Connection = "$upstream_connection";
  };
in
{
  services.nginx = {
    enableReload = true;

    settings = {
      worker_processes = "auto";
      worker_rlimit_nofile = 8192;
      events = { worker_connections = 4096; multi_accept = true; };

      http = {
        include = [ "${pkgs.mailcap}/etc/nginx/mime.types" ];
        types_hash_max_size = 4096;
        default_type = "application/octet-stream";

        server_tokens = false;
        client_max_body_size = "64m";
        ssl_protocols = [ "TLSv1.3" ];
        ssl_session_cache = [ [ "shared:tls:10m" ] ];

        sendfile = true;
        tcp_nopush = true;
        keepalive_timeout = 65;
        gzip = true;
        gzip_comp_level = 5;
        gzip_types = [ "text/css" "text/javascript" "application/json" "image/svg+xml" ];

        limit_req_zone = [ [ "$binary_remote_addr" "zone=login:10m" "rate=5r/m" ] ];
        proxy_cache_path = [ [ "/var/cache/nginx/app" "keys_zone=app:10m" "levels=1:2" "inactive=1h" "max_size=1g" ] ];

        # regular expressions are tried in this order
        map = [
          {
            args = [ "$http_user_agent" "$robot" ];
            rows = [ [ "default" 0 ] [ "~*(bot|crawler|spider)" 1 ] [ "~^curl/[0-9]{1,2}\\." 1 ] ];
          }
          # an empty header keeps connections to the upstream open
          {
            args = [ "$http_upgrade" "$upstream_connection" ];
            rows = [ [ "default" "upgrade" ] [ "" "" ] ];
          }
        ];

        upstream.app = {
          least_conn = true;
          server = [ [ "10.0.0.11:8080" "max_fails=3" "fail_timeout=10s" ] [ "10.0.0.12:8080" ] ];
          keepalive = 32;
        };

        server = {
          redirect = {
            listen = [ [ 80 ] [ "[::]:80" ] ];
            server_name = [ "example.test" "*.example.test" ];
            return = [ 301 "https://$host$request_uri" ];
          };

          site = tls // {
            server_name = [ "example.test" ];
            root = "/srv/www";
            error_page = [ [ 404 "/404.html" ] [ 502 503 504 "/busy.html" ] ];

            location = {
              "/".try_files = [ "$uri" "$uri/" "@app" ];
              "/assets/" = { expires = "30d"; access_log = [ [ "off" ] ]; };

              "@app" = {
                proxy_pass = "http://app";
                proxy_http_version = "1.1";
                proxy_set_header = forwarded;
                proxy_cache = "app";
                proxy_cache_valid = [ [ 200 302 "10m" ] [ 404 "1m" ] ];
                # a page for one user never reaches another
                proxy_cache_bypass = [ "$http_cookie" "$http_authorization" ];
                proxy_no_cache = [ "$http_cookie" "$http_authorization" ];
                proxy_cache_use_stale = [ "error" "timeout" "updating" ];
                proxy_buffers = { number = 8; size = "16k"; };
              };

              # nginx runs these one after the other
              "= /login" = {
                rewrites = [
                  { "if" = { condition = [ "$robot" ]; return = 403; }; }
                  { set = [ "$target" "/session/new" ]; }
                  { rewrite = [ "^" "$target" "break" ]; }
                ];
                limit_req = [ [ "zone=login" "burst=10" "nodelay" ] ];
                proxy_pass = "http://app";
                proxy_set_header = forwarded;
              };

              # the first rule that matches decides
              "/admin/" = {
                access = [{ allow = "10.0.0.0/8"; } { allow = "2001:db8::/32"; } { deny = "all"; }];
                proxy_pass = "http://app";
              };
            };

            # native text, as in an nginx.conf
            statements = [
              ''
                location ~ "^/v[0-9]{1,2}/" {
                  # a brace in quotes } ends nothing
                  proxy_pass http://app;
                  sub_filter "</body>" "<!-- $request_id; --></body>";
                }
              ''
            ];
          };
        } // lib.mapAttrs
          (name: target: tls // {
            server_name = [ name ];
            location = {
              "/" = { auth_request = "/verify"; proxy_pass = target; proxy_set_header = forwarded; };
              "= /verify" = {
                internal = true;
                proxy_pass = "http://127.0.0.1:9091/verify";
                proxy_pass_request_body = false;
                proxy_set_header = { Content-Length = ""; X-Original-URI = "$request_uri"; };
              };
            };
          })
          protected;
      };

      stream = {
        upstream.database.server = [ [ "10.0.0.21:5432" ] [ "10.0.0.22:5432" "backup" ] ];
        server.database = {
          listen = [ [ "127.0.0.1:5432" ] ];
          proxy_pass = "database";
          proxy_connect_timeout = "3s";
        };
      };
    };

    virtualHosts."status.example.test".locations."/".root = "/srv/status";
  };

  # only `virtualHosts` do this for nginx
  security.acme = {
    acceptTerms = true;
    certs."example.test" = {
      extraDomainNames = lib.attrNames protected;
      dnsProvider = "rfc2136";
      environmentFile = "/run/secrets/acme";
      group = "nginx";
      reloadServices = [ "nginx.service" ];
    };
  };
  systemd.services."acme-example.test" = {
    before = [ "nginx.service" ];
    wantedBy = [ "nginx.service" ];
  };
}
