{ lib, runtime, schema }:
let
  evaluate = scope: modules: ((runtime { inherit lib schema scope; }).eval modules).text;
  inspect = settings:
    let sample = (runtime { inherit lib schema; }).eval [{ inherit settings; }]; in
    assert sample.declared == settings;
    { inherit (sample) document text; };
  sweep = import ./sweep.nix { inherit lib schema; inherit (runtime { inherit lib schema; }) plan; };
  secondary = import ../../../../examples/bind/secondary.nix;
  named = settings: evaluate "named" [{ inherit settings; }];
  includeFile = scope: settings: builtins.toFile "bind-${scope}.conf" (evaluate scope [{ inherit settings; }]);
  first = includeFile "named" { view = [{ name = "middle"; }]; };
  before = includeFile "options" { recursion = false; };
  last = includeFile "options" { max-cache-ttl = "1h"; };
  ordered = {
    order = [{ acl = "zebra"; } "options" { acl = "alpha"; } "view" "include" "view"];
    acl = { alpha = [{ acl = "zebra"; }]; zebra = [{ acl = "any"; }]; };
    options = {
      order = [ "include" "directory" "include" ];
      include = [ before last ];
      directory = "/tmp";
    };
    include = [ first ];
    view = [{ name = "first"; } { name = "last"; }];
  };
  staff = import ../../../../examples/bind/staff.nix;
  options = evaluate "options";
  pair = class: policy: { inherit class policy; };
  checkNames = entries: options [{ settings.check-names = entries; }];
  rejects = settings: !(builtins.tryEval (builtins.deepSeq (named settings) true)).success;
  invalid = settings:
    let sample = (runtime { inherit lib schema; }).eval [{ inherit settings; }]; in
    lib.all (value: !(builtins.tryEval (builtins.deepSeq value true)).success) [ sample.declared sample.text ];
in
assert invalid { zone.primary.example.update-policy.local.bad = 1; };
assert invalid { continue = [{ file = "start"; tail = [{ slash.invalid = 1; }]; }]; };
assert rejects { order = [{ outPath = "include"; }]; include = [ "one" ]; };
assert rejects { order = [ "include" "include" ]; include = [ "one" ]; };
assert named { order = [ ]; include = [ "one" ]; } == named { include = [ "one" ]; };
assert rejects { order = [{ acl = "unknown"; }]; acl.a = [ ]; };
assert rejects { order = [{ acl = "a"; } { acl = "a"; }]; acl = { a = [ ]; b = [ ]; }; };
assert rejects { options.order = [ "directory" ]; };
assert lib.hasPrefix "acl \"zebra\"" (named ordered);
assert options [{ settings = ordered.options; }] == ''include "${before}";
directory "/tmp";
include "${last}";'';
assert rejects { options.disable-empty-zone = [ "a.example\\" ]; };
assert rejects { acl."two words\\" = [ ]; };
assert rejects { acl."edge;\\" = [ ]; };
assert rejects { continue = [{ file = "start"; tail = [{ word = "no; recursion yes"; }]; }]; };
assert rejects { continue = [{ file = "start"; tail = [{ word = "}"; }]; }]; };
assert rejects { continue = [{ file = "next"; open = [{ keyword = "view {"; }]; }]; };
assert rejects { continue = [{ file = "next"; tail = [{ braced = "value }; {"; }]; }]; };
assert rejects { continue = [{ file = "start"; close = [{ after = [{ word = "};"; }]; }]; }]; };
assert rejects { include = [ "part\\" ]; };
assert rejects { options.server-id.text = "edge\\"; };
assert rejects { plugin = [{ type = "query"; library = "example.so"; parameters = "}; recursion no; {"; }]; };
assert rejects { logging.channel = [{ name = "example"; file = { path = "service"; size = "1x"; }; }]; };
assert rejects { options.query-source.none.port = 1053; };
assert rejects { options.query-source.endpoint = { address = "none"; port = 1053; }; };
assert rejects { zone.primary.example.update-policy.rules = [{ grant = { identity = "client."; match.zonesub = "A"; }; }]; };
assert lib.all
  (low: rejects { options.fetch-quota-params = { frequency = 30; inherit low; high = "1."; discount = ".55"; }; })
  [ "0.123" "123456" "." ];
assert rejects { options.query-source.endpoint = { address = "*"; port = 65536; }; };
assert lib.all (network: rejects { acl.invalid = [{ inherit network; }]; })
  [ "10" "10/" "01/8" "10/33" "10.1/8" "256/8" "192.168.3/16" "::ffff:192.0/112" ];
assert rejects { options.dns64 = [{ prefix = "10/8"; }]; };
assert rejects { view = [{ name = "first"; dns64 = [{ prefix = "192.0.2.0/24"; }]; }]; };
assert lib.hasInfix "fe80::1%uplink/128;" (named { acl.local = [{ network = "fe80::1%uplink"; }]; });
assert rejects { options.query-source.endpoint.address = "10/8"; };
assert rejects { server = [{ prefix = "192.0.2.1"; query-source.address = "none"; }]; };
assert rejects { options.transfer-source.address = "::1"; };
assert rejects { options.dnstap = [{ entry.type = "all"; }]; };
assert rejects { zone.secondary."branch.test".primaries.addresses = [{ address = "192.0.2.1"; }]; };
assert rejects { options.dnstap-output = { mode = "file"; path = "tap"; size = "default"; }; };
assert rejects { options.max-cache-size = "1; recursion no"; };
# BIND would store another number for each of these
assert lib.all (value: rejects { options.max-cache-size = value; }) [ "-1" "-1%" "4294967297%" "18446744073709551616" ];
assert rejects { options.max-ixfr-ratio = "4294967297%"; };
assert rejects { options.max-journal-size = "-1m"; };
assert rejects { options.response-policy.dnsrps-enable = true; };
assert rejects { options.server-id = "hostname"; };
assert rejects { options.hostname.keyword = "hostname"; };
assert rejects { options.server-id = { text = "none"; keyword = "none"; }; };
assert rejects { options.listen-on = [{ port = 65536; acl = [ ]; }]; };
assert rejects { options.allow-transfer = { port = 65536; value = [ ]; }; };
assert rejects { options.dual-stack-servers = { port = 65536; addresses = [ ]; }; };
assert rejects { options.forwarders = { port = 70000; addresses = [ ]; }; };
assert lib.hasInfix "port 65535" (named { options.dual-stack-servers = { port = 65535; addresses = [ ]; }; });
{
  listeners = named {
    controls = [{ inet = [{ address = "127.0.0.1"; port = 9954; allow = [{ acl = "localhost"; }]; read-only = true; }]; }];
    statistics-channels = [{ inet = [{ address = "::1"; port = 8054; allow = [{ network = "::1/128"; }]; }]; }];
    options.deny-answer-addresses = {
      acl = [{ network = "192.0.2.0/24"; }];
      except-from = [ "example.test" ];
    };
  };
  documents = lib.mapAttrs (_: inspect) sweep // {
    ordered = inspect ordered;
    products = inspect {
      remote-servers."192.0.2.1".addresses = [{ server.address = "192.0.2.2"; }];
      zone.secondary."catalog.test".primaries.addresses = [
        { group.name = "192.0.2.1"; }
        { server = { address = "192.0.2.1"; port = 5353; }; }
      ];
      zone.primary."policy.test" = {
        file = "db";
        update-policy.rules = [
          { grant = { identity = "client."; match.zonesub = true; types = [ "A(2)" "AAAA" ]; }; }
          { deny = { identity = "client."; match.self = "."; }; }
        ];
      };
      options = {
        catalog-zones.zones = [{
          name = "catalog.test";
          default-masters.addresses = [{ server.address = "192.0.2.3"; }];
          in-memory = true;
        }];
        response-policy = {
          zones = [{ name = "policy.test"; policy.cname = "alias.test."; nsip-enable = true; }];
          nsip-enable = false;
        };
        dnstap = [{ type = "client"; mode = "response"; }];
        dnstap-output = { mode = "file"; path = "tap"; size = "1m"; versions = 2; };
        rrset-order = [{ type = "AAAA"; order = "order"; ordering = "cyclic"; }];
      };
      logging.channel = [{
        name = "example";
        file = { path = "test.log"; suffix = "increment"; size = "default"; versions = 2; };
        severity = { mode = "debug"; level = 3; };
      }];
      dnssec-policy.example.keys = [{
        role = "csk";
        storage.directory = true;
        lifetime = "P365D";
        algorithm = "RSASHA256";
        tags = { lower = 100; upper = 65000; };
        length = 2048;
      }];
    };
    metadata = inspect {
      masters.upstream.addresses = [{ server.address = "192.0.2.1"; }];
      plugin = [{ type = "query"; library = "example.so"; parameters = " inner { values; } "; }];
      dyndb = [{ name = "db"; library = "db.so"; parameters = " data; "; }];
      options = {
        fetch-quota-params = { frequency = 30; low = "0.10"; high = "0.30"; discount = "0.75"; };
        hostname.keyword = "none";
        server-id.keyword = "hostname";
        max-cache-size = "60%";
        max-journal-size = "1m";
        max-ixfr-ratio = "75%";
      };
    };
    bare = inspect {
      acl."edge\\" = [{ acl = "any"; }];
      options.allow-query = [{ acl = "edge\\"; }];
    };
    public = inspect {
      acl.signed = [{ key = "test.example"; }];
      key."test.example" = { algorithm = "hmac-sha256"; secret = ""; };
      server = [{ prefix = "192.0.2.1"; keys = "test.example"; }];
    };
    staff = inspect staff;
    secondary = inspect secondary;
    cases = inspect {
      logging.channel = [{ name = "duplicate"; stderr = true; } { name = "duplicate"; null = true; }];
      zone.primary."rules.test" = {
        file = "db";
        update-policy.rules = map
          (target: {
            grant = {
              identity = "client.";
              match.${target.name} =
                if target.name == "zonesub" then true else if target.name == "wildcard" then "*.rules.test." else ".";
            };
          })
          schema.scopes.target;
      };
      options = {
        query-source.none = true;
        forwarders = { addresses = [{ address = "192.0.2.1"; port = 0; }]; };
        fetch-quota-params = { frequency = 100; low = ".5"; high = "1."; discount = ".55"; };
      };
    };
    sockets = inspect {
      options = {
        query-source.endpoint = { address = "*"; port = 1053; };
        query-source-v6.none = true;
        notify-source-v6 = { address = "fe80::1%1"; port = 65535; };
        transfer-source = { address = "*"; port = "*"; };
      };
      remote-servers.upstream = {
        port = 53;
        source = { address = "192.0.2.1"; port = 53; };
        source-v6 = { address = "2001:db8::1"; port = 853; };
        addresses = [{ server = { address = "192.0.2.1"; port = 5353; }; }];
      };
    };
    continuation = inspect {
      continue = [{
        file = builtins.toFile "header.inc" ''zone "edge.test"'';
        tail = [{
          block = [
            [{ word = "type"; } { word = "primary"; }]
            [{ word = "file"; } { text = "file.db"; }]
            [{ word = "allow-query"; } { block = [ [{ negate = true; } { word = "192.0.2.0"; } { slash = true; } { word = "24"; }] ]; }]
          ];
        }];
      }];
      options.continue = [{
        file = builtins.toFile "option.inc" "recursion";
        tail = [{ word = "no"; }];
      }];
    };
    boundary = inspect {
      continue = [{
        open = [
          { keyword = "view"; args = [{ text = "first"; }]; before = [ [{ word = "recursion"; } { word = "no"; }] ]; }
          { keyword = "zone"; args = [{ text = "edge.test"; }]; }
        ];
        file = builtins.toFile "tail.inc" ''type primary; file "db"; }; };'';
      }];
    };
    crossed = inspect {
      continue = [{
        open = [{ keyword = "options"; }];
        file = builtins.toFile "middle.inc" ''recursion no; }; acl "branch" {'';
        tail = [{ word = "192.0.2.0"; } { slash = true; } { word = "24"; }];
        close = [{ }];
      }];
    };
    payload = inspect {
      continue = [{
        file = builtins.toFile "library.inc" ''dyndb sample "sample.so"'';
        tail = [{ braced = " example.nil. arpa. "; }];
      }];
    };
    nested = inspect {
      continue = [
        {
          file = builtins.toFile "acl.inc" ''acl "staff" {'';
          close = [{ before = [ [{ word = "192.0.2.0"; } { slash = true; } { word = "24"; }] ]; }];
        }
        {
          file = builtins.toFile "nested.inc" ''view "first" { zone "edge.test" { type primary;'';
          tail = [{ word = "file"; } { text = "db"; }];
          close = [{ } { }];
        }
      ];
    };
    trailing = inspect {
      zone.primary."edge.test".file = "db";
      options.continue = [{
        file = builtins.toFile "rpz.inc" ''response-policy { zone "edge.test";'';
        close = [{ after = [{ word = "recursive-only"; } { word = "no"; }]; }];
      }];
    };
    included = inspect {
      zone.block = [{
        name = "edge.test";
        continue = [{ file = builtins.toFile "next.inc" "include"; tail = [{ text = "/dev/null"; }]; }];
        primaries.addresses = [{ server.address = "192.0.2.1"; }];
        include = [ (builtins.toFile "type.inc" "type secondary;") ];
      }];
    };
    aliases = inspect {
      zone.block = [
        { name = "primary.test"; file = "db"; type = "master"; order = [ "file" "type" ]; }
        { name = "secondary.test"; primaries.addresses = [{ server.address = "192.0.2.1"; }]; type = "slave"; }
      ];
    };
    roots = inspect {
      order = [ "zone.block" "options" "zone.block" ];
      options.recursion = false;
      zone.block = [
        { name = "."; include = [ (builtins.toFile "root.inc" ''type hint; file "db.hint";'') ]; }
        { name = "."; include = [ (builtins.toFile "redirect.inc" ''type redirect; file "db";'') ]; }
      ];
    };
    shared = inspect {
      view = [
        { name = "first"; zone.primary."edge.test".file = "db"; }
        {
          name = "second";
          zone.block = [{ name = "edge.test"; include = [ (builtins.toFile "view.inc" ''in-view "first";'') ]; }];
        }
        {
          name = "third";
          zone.block = [{
            name = "edge.test";
            order = [ "forwarders" "forward" "in-view" ];
            forwarders.addresses = [{ address = "192.0.2.1"; }];
            forward = "only";
            in-view = "first";
          }];
        }
      ];
    };
    forwarding = inspect {
      include = [ (includeFile "named" { acl.local = [{ network = "192.0.2.0/24"; }]; }) ];
      options.include = [ (includeFile "options" { recursion = false; }) ];
      view = [
        {
          name = "inside";
          match-clients = [{ acl = "local"; }];
          zone.primary."example.test".include = [ (includeFile "zone.primary" { file = "db"; }) ];
        }
        {
          name = "outside";
          zone.in-view."example.test" = {
            view = "inside";
            forward = "only";
            forwarders.addresses = [{ address = "192.0.2.1"; port = 5353; }];
          };
        }
      ];
    };
    compact = inspect {
      acl.campus = map (network: { inherit network; }) [ "10/8" "172.16/12" "192.168/16" "192.0.2/24" "10/20" ];
      server = [{ prefix = "172.16/12"; bogus = true; }];
    };
    scoped = inspect { acl.local = [{ network = "fe80::1%1"; }]; };
    recursive = inspect { acl.nested = [{ negate.group = [{ network = "::1/128"; }]; }]; };
  };
  staff = evaluate "named" [{ settings = staff; }];
  file = (builtins.head staff.view).zone.primary."example.test".file;
  endpoints = named (secondary // {
    options = {
      notify = "explicit";
      query-source.endpoint.address = "*";
      transfer-source-v6.address = "2001:db8::1";
      max-cache-ttl = "2h";
      fetches-per-server = { fetches = 4; response = "fail"; };
      dual-stack-servers.addresses = [
        { host = { name = "ns.example.test"; port = 53; }; }
        { server.address = "2001:db8::53"; }
      ];
    };
    logging.channel = [{ name = "console"; stderr = true; }];
    logging.category = [{ name = "default"; destinations = [ "console" ]; }];
    zone = secondary.zone // {
      stub."branch.test".primaries.addresses = [{ server.address = "192.0.2.2"; }];
      static-stub."static.test".server-addresses = [ "192.0.2.4" ];
    };
  });
  roots = named {
    zone.mirror."." = { };
    zone.redirect.".".primaries.addresses = [{ server.address = "192.0.2.1"; }];
  };
  hints = named { zone.hint.".".file = "root.hints"; };
  policies = named {
    dnssec-policy.example = { };
    key-store.local.directory = "/tmp";
    options.listen-on = [{ port = 53; acl = [{ acl = "any"; }]; }];
    options.notify = true;
  };
  merged = options [
    {
      settings = {
        check-mx = "warn";
        disable-empty-zone = [ "a.example" ];
        recursion = lib.mkDefault true;
      };
    }
    {
      settings = {
        disable-empty-zone = lib.mkBefore [ "b.example" ];
        recursion = false;
      };
    }
  ];
  aliases = options [{
    settings = {
      check-names = [ (pair "master" "warn") (pair "response" "ignore") ];
      port = 0;
      recursion = true;
    };
  }];
  response = checkNames [ (pair "response" "warn") (pair "response" "fail") ];
  repeated = options [{ settings.disable-empty-zone = [ "a.example" "a.example" ]; }];
  duplicate = checkNames [ (pair "primary" "warn") (pair "primary" "fail") ];
  conflict = checkNames [ (pair "master" "warn") (pair "primary" "warn") ];
  zone = evaluate "zone.primary" [{ settings.check-names = "warn"; }];
  port = options [{ settings.port = 65534; }];
}
