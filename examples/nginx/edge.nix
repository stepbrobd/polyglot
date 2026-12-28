{
  services.nginx.settings.http = {
    server_tokens = false;
    log_format = [ [ "timed" ''$remote_addr "$request" $status $request_time'' ] ];
    access_log = [ [ "syslog:server=unix:/dev/log" "timed" ] ];

    upstream.app = {
      server = [ [ "127.0.0.1:8080" ] [ "127.0.0.1:8081" "backup" ] ];
      keepalive = 16;
    };

    server.edge = {
      listen = [ [ 80 "default_server" ] [ "[::]:80" "default_server" ] ];
      server_name = [ "edge.example.test" ];
      location = {
        "= /health".return = [ 200 "service ready" ];
        "/" = {
          proxy_pass = "http://app";
          proxy_set_header = { Host = "$host"; Connection = ""; };
          proxy_read_timeout = "1m30s";
        };
      };
    };
  };
}
