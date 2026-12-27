{ lib, eval, rejects, documents, ... }:
let
  common.settings = {
    check-mx = "warn";
    disable-empty-zone = [ "a.example" ];
    recursion = lib.mkDefault true;
  };
  local.settings = {
    recursion = false;
    disable-empty-zone = lib.mkBefore [ "b.example" ];
  };
  sys = eval [ common local ];
  cfg = sys.config.services.bind;
  expected = lib.concatStringsSep "\n" [
    "check-mx warn;"
    "disable-empty-zone b.example;"
    "disable-empty-zone a.example;"
    "recursion no;"
  ];
  get = defs: (eval defs).config.services.bind;
  handwritten = { extraOptions = "version none;"; };
  custom = { configFile = "/etc/custom-named.conf"; };
in
assert cfg.checkConfig;
assert cfg.extraOptions == expected;
assert lib.hasInfix "pid-file \"/run/named/named.pid\";\n  ${expected}\n};" cfg.configFile.text;
assert lib.hasInfix "forward ${cfg.forward};" cfg.configFile.text;
assert (get [ handwritten ]).extraOptions == handwritten.extraOptions;
assert (get [ handwritten { settings = { }; } ]).extraOptions == handwritten.extraOptions;
assert (get [ custom ]).configFile == custom.configFile;
assert rejects (get [ common custom ]).configFile;
assert rejects (get [ common handwritten ]).extraOptions;
assert rejects (get [{ settings.forward = "first"; }]).extraOptions;
assert documents sys "check-names" "options.check-names" "doc/misc/options:98";
cfg.configFile
