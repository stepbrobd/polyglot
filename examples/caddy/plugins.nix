# Directives and global options of plugins go by name. Plugins that only extend a directive,
# such as a DNS provider or an encoder, need nothing special.
{ pkgs, ... }:
{
  services.caddy = {
    package = pkgs.caddy.withPlugins {
      plugins = [
        "github.com/caddy-dns/cloudflare@v0.2.4"
        "github.com/relvacode/caddy-oidc@v0.4.3"
        "github.com/ueffel/caddy-brotli@v1.7.0"
      ];
      hash = "sha256-k6c9IJH3Fad3z6wEhINuMHn/xsk7e0k78u0gYAudQQ0=";
    };

    settings = {
      global.option = [{
        name = "oidc";
        args = [ "staff" ];
        block = [
          { name = "issuer"; args = [ "https://sso.example.test/oauth2/openid/caddy" ]; }
          { name = "client_id"; args = [ "caddy" ]; }
          { name = "scope"; args = [ "openid" "email" "profile" ]; }
          {
            name = "authenticate";
            args = [ "cookie" ];
            block = [
              { name = "name"; args = [ "session" ]; }
              # caddy reads the variable when it starts, so the secret stays out of the store
              { name = "secret"; args = [ "\"{env.SESSION_SECRET}\"" ]; }
              { name = "same_site"; args = [ "lax" ]; }
            ];
          }
        ];
      }];

      site."app.example.test" = [
        {
          tls.block = [{
            name = "issuer";
            args = [ "acme" ];
            block = [{ name = "dns"; args = [ "cloudflare" "{env.CF_API_TOKEN}" ]; }];
          }];
        }
        { encode.block = [{ name = "br"; args = [ "5" ]; } { name = "gzip"; }]; }
        {
          directive = {
            name = "oidc";
            args = [ "staff" ];
            block = [{ name = "allow"; block = [{ name = "user"; args = [ "*" ]; }]; }];
          };
        }
        { reverse_proxy.args = [ "127.0.0.1:8080" ]; }
      ];
    };
  };
}
