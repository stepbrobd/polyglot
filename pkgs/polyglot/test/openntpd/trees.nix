{ lib }:
let
  empty."" = [ ];
  quote = s: ''"${s}"'';
  address = s: { STRING = [ (quote s) ]; };
  line = before: main: { "grammar main '\\n'" = [ before main ]; };
  file = entries: builtins.foldl' line empty entries;
  options = name: xs:
    let
      one = "${name}_opt";
      many = "${name}_opts_l";
      add = before: item: { "${many} ${one}" = [ before item ]; };
    in
    if xs == [ ] then empty else {
      "$@ ${many}" = [ (builtins.foldl' add { ${one} = [ (builtins.head xs) ]; } (builtins.tail xs)) ];
    };
  number = kind: n: { ${kind} = [{ "${lib.toUpper kind} NUMBER" = [ n ]; }]; };
  weight = number "weight";
  trusted.trusted = [{ TRUSTED = [ ]; }];
  refid = s: { refid = [{ "REFID STRING" = [ (quote s) ]; }]; };
  query = s: { "QUERY FROM STRING" = [ s ]; };
  listen = xs: { "LISTEN ON address listen_opts" = [ (address "127.0.0.1") (options "listen" xs) ]; };
  server = xs: { "SERVER address server_opts" = [ (address "192.0.2.1") (options "server" xs) ]; };
  sensor = xs: { "SENSOR STRING sensor_opts" = [ (quote "*") (options "sensor" xs) ]; };
  url = address "https://192.0.2.10/time";
  constraint = ip: { "CONSTRAINT FROM urllist" = [{ "urllist address" = [{ url = [ url ]; } (address ip)]; }]; };
  mixed = builtins.foldl' line { "grammar '\\n'" = [ empty ]; } [
    (listen [ ])
    (listen [ (number "rtable" "1") (number "rtable" "2") ])
    (query (quote "192.0.2.2"))
    (server [ ])
    (query (quote "2001:db8::1"))
    { "SERVERS address server_opts" = [ (address "2001:db8::2") (options "server" [ trusted (weight "5") ]) ]; }
    { "CONSTRAINTS FROM url" = [ url ]; }
    (constraint "192.0.2.3")
    (sensor [ ])
    (sensor [ (number "correction" "-127000000") (refid "GPS") (number "stratum" "15") (weight "10") trusted ])
  ];
in
{
  accepted = [
    empty
    mixed
    (file [ (query (quote "::1")) (server [ (weight "1") (weight "10") ]) ])
  ] ++ map (n: file [ (server [ (weight (toString n)) ]) ]) (lib.range 1 10);
  deferred = map (entry: file [ entry ]) [
    (server [ (weight "0") ])
    (server [ (weight "11") ])
    (query (quote "999.0.2.1"))
    (sensor [ (number "stratum" "16") ])
    (sensor [ (number "correction" "-127000001") ])
    (sensor [ (refid "ABCDE") ])
    (constraint "example.invalid")
  ];
  invalid = [
    { "grammar error '\\n'" = [ empty ]; }
    { "grammar main '\\n'" = [ empty ]; }
    (file [ (query "server") ])
    (file [ (query (quote "a\nserver")) ])
    (file [ (query (quote ''x" trusted "'')) ])
    (file [ (query (quote (lib.concatStrings (lib.replicate 256 "x")))) ])
    (file [ (server [ (weight "2 trusted") ]) ])
    (file [ (server [ (weight "1000000000000000000") ]) ])
    (file [ (server [ (number "stratum" "1") ]) ])
  ];
}
