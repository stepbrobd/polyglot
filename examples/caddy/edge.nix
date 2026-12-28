{
  services.caddy.caddyfile = {
    global = {
      grace_period = "10s";
      servers = [{ block = [{ name = "protocols"; args = [ "h1" "h2" ]; }]; }];
    };
    site."http://edge.example.test" = [
      { matcher = { name = "status"; args = [ "path" "/health" ]; }; }
      { respond.args = [ "@status" ''"service ready"'' "200" ]; }
      { reverse_proxy.args = [ "127.0.0.1:8080" ]; }
    ];
  };
}
