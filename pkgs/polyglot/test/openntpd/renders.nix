{ lib, runtime, schema }:
let
  api = runtime { inherit lib schema; };
  tree = api.syntax.build;
  server = tree.main.server (tree.address.string ''"192.0.2.1"'')
    (tree.server_opts.server-opts-l
      (api.syntax.list.server_opts_l (map (n: tree.server_opt.weight (tree.weight.weight n)) [ "1" "10" ])));
  query = tree.main.query-from ''"::1"'';
  rows = import ./trees.nix { inherit lib; };
  sample = modules: let result = api.eval modules; in { inherit (result) text document; };
  file = tree: sample [{ settings.file = tree; }];
  document = value: { scope = "root"; items = [{ form = "root.file"; args = { inherit value; }; }]; };
  group = prefix: values: builtins.listToAttrs
    (lib.imap0 (i: tree: lib.nameValuePair "${prefix}${toString i}" (file tree)) values);
  reject = value: !(builtins.tryEval (builtins.deepSeq (api.render value) true)).success;
  testServer = arg: { server = { address = "192.0.2.1"; options = [ arg ]; }; };
  testSensor = arg: { sensor = { device = "nmea0"; options = [ arg ]; }; };
  invalid = [
    { query = "192.0.2.900"; }
    { listen = { address = "127.0.0.1"; rtables = [ (-1) ]; }; }
    { listen = { address = "127.0.0.1"; rtables = [ 2147483648 ]; }; }
    { server.address = ""; }
    { server.address = "x\nserver"; }
    { server.address = "\\"; }
    { server.address = ''x" y''; }
    { server.address = lib.concatStrings (lib.replicate 256 "a"); }
    { constraint = { url = "https://192.0.2.10/time"; addresses = [ "server" ]; }; }
    (testServer { weight = 0; })
    (testServer { weight = 11; })
    (testServer { trusted = false; })
    (testServer { trusted = { unknown = "x"; }; })
    (testServer { weight = 3; trusted = true; })
    (testServer { stratum = 2; })
    (testSensor { refid = ""; })
    (testSensor { refid = "ABCDE"; })
    (testSensor { stratum = 0; })
    (testSensor { stratum = 16; })
    (testSensor { correction = -127000001; })
    (testSensor { correction = 127000001; })
    (testSensor { syntax = { TRUSTED = [ ]; }; })
  ];
  before.settings.directives = lib.mkBefore [
    { listen = { address = "127.0.0.1"; rtables = [ 1 2 ]; }; }
    { query = "192.0.2.1"; }
  ];
  main.settings.directives = [
    {
      server = {
        address = "192.0.2.1";
        options = [{ weight = 1; } { trusted = true; } { weight = 10; }];
      };
    }
    { query = "2001:db8::1"; }
    { servers.address = "2001:db8::2"; }
    {
      sensor = {
        device = "*";
        options = [
          { correction = -127000000; }
          { correction = 127000000; }
          { refid = "GPS"; }
          { stratum = 1; }
          { stratum = 15; }
          { weight = 5; }
          { trusted = true; }
        ];
      };
    }
  ];
  after.settings.directives = lib.mkAfter [
    { constraints = "https://192.0.2.10/time"; }
    {
      constraint = {
        url = "https://192.0.2.10/time";
        addresses = [ "192.0.2.9" "2001:db8::9" ];
      };
    }
    { syntax = query; }
  ];
  combined = sample [ after main before ];
  peers = (import ../../../../examples/openntpd/peers.nix).services.openntpd;
in
assert tree.grammar.main (tree.grammar.main tree.grammar.empty query) server == builtins.elemAt rows.accepted 2;
assert !(builtins.tryEval (api.syntax.list.server_opts_l [ ])).success;
assert combined == sample [ before after main ];
assert lib.all (tree: reject { file = tree; }) rows.invalid;
assert lib.all (bad: reject { directives = [ bad ]; }) invalid;
assert lib.all (tree: (file tree).document == document tree) (rows.accepted ++ rows.deferred);
{
  invalid = map document rows.invalid;
  documents = group "file" rows.accepted // group "deferred" rows.deferred // {
    inherit combined;
    example = sample [ peers ];
    gateway = sample [ (import ../../../../examples/openntpd/gateway.nix { inherit lib; }).services.openntpd ];
    literal = sample [{ settings.directives = [{ server.address = "server"; }]; }];
    mixed = sample [{ settings = { directives = [ (testServer { weight = 6; }) ]; file = builtins.elemAt rows.accepted 2; }; }];
  };
}
