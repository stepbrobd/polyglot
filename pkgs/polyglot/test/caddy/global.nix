{ lib }:
let
  args = fields: { args = fields; };
  options = {
    acme_ca = "https://ca.example.test";
    acme_ca_root = "/etc/ssl/certs/ca-certificates.crt";
    acme_dns = { };
    acme_eab = { };
    admin = args [ "off" ];
    auto_https = args [ "off" ];
    cert_issuer = [ (args [ "internal" ]) ];
    cert_lifetime = "24h";
    debug = true;
    default_bind = [ (args [ "127.0.0.1" ]) ];
    default_sni = "localhost";
    dns = args [ "http" ];
    ech = args [ "example.test" ];
    email = "admin@example.test";
    events.block = [ ];
    fallback_sni = "localhost";
    filesystem = [{ args = [ "local" "os" ]; }];
    grace_period = "10s";
    http_port = 8080;
    https_port = 8443;
    import = [ (args [ "missing.conf" ]) ];
    key_type = "ed25519";
    local_certs = true;
    log = [ (args [ "default" ]) ];
    metrics = { };
    ocsp_interval = "10m";
    ocsp_stapling = args [ "off" ];
    on_demand_tls.block = [{ name = "ask"; args = [ "http://127.0.0.1" ]; }];
    option = [ (args [ "staff" ] // { name = "oidc"; }) ];
    order = [ (args [ "method" "before" "fs" ]) ];
    persist_config = args [ "off" ];
    pki.block = map (name: { name = "ca"; args = [ name ]; }) [ "alpha" "beta" ];
    preferred_chains = args [ "smallest" ];
    renew_interval = "10m";
    renewal_window_ratio = args [ "0.3" ];
    servers = [{ block = [{ name = "protocols"; args = [ "h1" "h2" ]; }]; }];
    shutdown_delay = "1s";
    skip_install_trust = true;
    storage = args [ "file_system" ] // { block = [{ name = "root"; args = [ "/data" ]; }]; };
    storage_check = args [ "off" ];
    storage_clean_interval = args [ "off" ];
    tls_automate_names = [ (args [ "localhost" ]) ];
    tls_resolvers = args [ "192.0.2.1:53" ];
  };
in
lib.mapAttrs
  (name: value: {
    global.${name} = value;
    site.":8881" = [{ respond.args = [ "200" ]; }];
  })
  options
