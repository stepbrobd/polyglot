{ base, lib, root, bgp, inspect, rejects, session }:
let
  text = exec: root.render { filter.sample.exec = lib.toList exec; };
  policy = import: root.render { protocol.bgp.transit4 = session // { ipv4 = { inherit import; export = "none"; }; }; };
  names = settings: map (item: item.args.name or "") (root.eval [{ inherit settings; }]).document.items;
  result = value: { return = "int"; exec = [ "return ${value};" ]; };
  sample = {
    syntax.define = { BOGONS = "[ 10.0.0.0/8+, 192.168.0.0/16+ ]"; SESSION_KEY = ''"testcase"''; };
    function.is_bogon = {
      args = [{ name = "candidate"; type = "prefix"; }];
      return = "bool";
      exec = [ "return candidate ~ BOGONS;" ];
    };
    filter.admit.exec = [
      ''
        # a closing } or a "quote in a comment has no effect
        if is_bogon(net) then { print "dropped }; ", net; reject; }
      ''
      { cmd = [{ "IF term THEN cmd" = [ "net.len > 24" "reject;" ]; }]; }
      "accept; /* } */"
    ];
    protocol = base.protocol // {
      static.pool.ipv4 = { };
      static.pool.statements = [ "route 192.0.2.0/24 unreachable;" ''route 198.51.100.0/24 via "eth0" { bgp_med = 5; };'' ];
      bgp.transit4 = session // {
        debug = "{ states, events }";
        ipv4 = {
          import.filter = "admit";
          export.where = ''proto = "pool"'';
          import-limit = "1000 action block";
        };
      };
      bgp.transit5 = session // {
        neighbor = { address = "192.0.2.12"; as = 64514; };
        password.symbol = "SESSION_KEY";
        ipv4 = { import.inline = "{ if is_bogon(net) then reject; accept; }"; export = "none"; };
      };
    };
  };
in
assert lib.all (value: rejects (text value)) [
  ""
  " "
  "reject; }"
  "} {"
  "if true then { reject;"
  "print \"open;"
  "accept; # open"
  "accept; /* open"
  "include \"other.conf\";"
  "# closed\ninclude \"other.conf\";\n"
  "accept;\n\tinclude\t\"other.conf\";"
];
assert lib.all (value: lib.hasInfix value (text value)) [
  "accept;"
  "accept; # closed }\n"
  "print \"include \", \"}\"; accept;"
  "/** } **/ accept; /* \" */"
  "bgp_med = 4 / 2; accept;"
];
# a separator could end the statement that contains a value
assert rejects (policy { where = "true; import table on"; });
assert lib.hasInfix "import where true;" (policy { where = "true"; });
assert lib.all (settings: rejects (bgp.render settings)) [
  { debug = "all; neighbor 192.0.2.9 as 1"; }
  { debug = "all } protocol bgp other {"; }
  { disable-after-cease = "{ cease }; neighbor 192.0.2.9 as 1"; }
];
assert bgp.render { debug = "all"; } == "debug all;";
# a text reference needs a term, which BIRD evaluates, or a definition in another file
assert rejects (root.render { protocol.bgp.transit4 = session // { password.symbol = "SECRET"; }; });
assert rejects (root.render { define.SECRET = 4; protocol.bgp.transit4 = session // { password.symbol = "SECRET"; }; });
assert rejects (root.render { protocol.bgp.transit4 = session // { interface.symbol = "UPLINK"; }; });
assert lib.hasInfix "password SECRET;"
  (root.render { include = [ "secrets.conf" ]; protocol.bgp.transit4 = session // { password.symbol = "SECRET"; }; });
# words in text suggest an order, except in strings and comments
assert names { function = { first = result "second()"; second = result "1"; }; } == [ "second" "first" ];
assert names { function = { first = result "'second'()"; second = result "1"; }; } == [ "second" "first" ];
assert names { function = { first = result "1 /* second */"; second = result "first()"; }; } == [ "first" "second" ];
assert names { function.first = result "second" // { args = [{ name = "second"; type = "int"; }]; }; function.second = result "1"; }
  == [ "first" "second" ];
inspect [{ settings = base // sample; }]
