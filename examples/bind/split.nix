# One server for two audiences. Clients inside resolve every name, with a filter and with
# their own copy of the zone. Everyone else gets the signed public zone.
{ config, lib, pkgs, ... }:
let
  inside = {
    ns = "10.0.0.53";
    www = "10.0.0.80";
    git = "10.0.0.81";
    printer = "10.0.0.90";
  };
  outside = {
    ns = "192.0.2.53";
    www = "192.0.2.80";
  };
  secondaries = [ "198.51.100.53" "2001:db8:53::1" ];

  zone = name: hosts: pkgs.writeText name ''
    $TTL 3600
    @ IN SOA ns.example.test. hostmaster.example.test. ( 2026122801 3600 900 604800 300 )
      IN NS ns.example.test.
    ${lib.concatStrings (lib.mapAttrsToList (host: address: "${host} IN A ${address}\n") hosts)}
  '';
  public = zone "public.zone" outside;
  filter = pkgs.writeText "filter.zone" ''
    $TTL 300
    @ IN SOA localhost. root.localhost. ( 1 3600 900 604800 300 )
      IN NS localhost.
    telemetry.example.net CNAME .
    *.telemetry.example.net CNAME .
  '';

  acl = name: [{ acl = name; }];
  network = map (network: { inherit network; });
in
{
  services.bind = {
    directory = "/var/lib/named";
    settings = {
      acl = {
        clients = [{ acl = "localhost"; }] ++ network [ "10.0.0.0/8" "2001:db8:10::/48" ];
        secondaries = network secondaries;
      };

      tls.public = {
        cert-file = "/var/lib/acme/ns.example.test/fullchain.pem";
        key-file = "/var/lib/acme/ns.example.test/key.pem";
        protocols = [ "TLSv1.3" ];
      };
      http.queries.endpoints = [ "/dns-query" ];

      options = {
        version.keyword = "none";
        minimal-responses = "no-auth-recursive";
        listen-on = [
          { acl = acl "any"; }
          { port = 853; tls = "public"; acl = acl "any"; }
          { port = 443; tls = "public"; http = "queries"; acl = acl "clients"; }
        ];
        listen-on-v6 = [{ acl = acl "any"; }];
        rate-limit = { responses-per-second = 10; exempt-clients = acl "clients"; };
      };

      dnssec-policy.rotating = {
        keys = [
          { role = "ksk"; lifetime = "P1Y"; algorithm = "ecdsap256sha256"; }
          { role = "zsk"; lifetime = "P60D"; algorithm = "ecdsap256sha256"; }
        ];
        nsec3param = { iterations = 0; optout = false; salt-length = 0; };
      };

      # the first view that matches a client answers it
      view = [
        {
          name = "inside";
          match-clients = acl "clients";
          recursion = true;
          allow-recursion = acl "clients";
          prefetch = { trigger = 2; eligible = 9; };
          response-policy = {
            zones = [{ name = "filter.local"; policy.action = "given"; log = true; }];
            break-dnssec = true;
          };
          zone.primary = {
            "example.test".file = "${zone "inside.zone" inside}";
            "filter.local" = { file = "${filter}"; allow-query = acl "none"; };
          };
          # names of a partner network, asked over its tunnel
          zone.forward."partner.example" = {
            forward = "only";
            forwarders.addresses = [{ address = "10.8.0.53"; }];
          };
        }
        {
          name = "outside";
          match-clients = acl "any";
          recursion = false;
          # BIND keeps the signed copy and its journal beside this file
          zone.primary."example.test" = {
            file = "public.zone";
            dnssec-policy = "rotating";
            allow-transfer.aml = acl "secondaries";
            also-notify.addresses = map (address: { server = { inherit address; }; }) secondaries;
          };
        }
      ];

      logging = {
        channel = [
          { name = "journal"; stderr = true; severity.mode = "info"; print-category = true; }
          { name = "filtered"; file = { path = "filtered.log"; versions = 5; size = "10m"; }; print-time = "iso8601"; }
        ];
        category = [
          { name = "default"; destinations = [ "journal" ]; }
          { name = "rpz"; destinations = [ "filtered" ]; }
          { name = "lame-servers"; destinations = [ "null" ]; }
        ];
      };
      statistics-channels = [{ inet = [{ address = "127.0.0.1"; port = 8053; allow = acl "localhost"; }]; }];
    };
    # the check runs in a copy of the directory
    preCheckConfig = "cp ${public} work/public.zone";
  };
  systemd.tmpfiles.settings.zones."${config.services.bind.directory}/public.zone"."L+".argument = "${public}";
}
