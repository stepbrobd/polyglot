Evidence is available before a release passes the schema recipe.

  $ mkdir -p bin/named doc/misc lib/isccfg/include/isccfg lib/isc/include/isc
  $ touch bin/named/server.c bin/named/config.c
  $ touch lib/isc/netaddr.c lib/isc/netscope.c
  $ touch lib/isc/lex.c lib/isc/parseint.c lib/isc/include/isc/lex.h
  $ touch lib/isccfg/check.c lib/isccfg/namedconf.c lib/isccfg/parser.c
  $ touch lib/isccfg/include/isccfg/check.h lib/isccfg/include/isccfg/grammar.h
  $ cat > configure.ac <<'EOF'
  > m4_define([bind_VERSION_MAJOR], 9)dnl
  > m4_define([bind_VERSION_MINOR], 20)dnl
  > m4_define([bind_VERSION_PATCH], 31)dnl
  > m4_define([bind_VERSION_EXTRA], )dnl
  > EOF
  $ echo 'OPTIONS_FILES = primary.zoneopt' > doc/misc/Makefile.am
  $ write_options() {
  >   cat > doc/misc/options <<EOF
  > acl <string> { <address_match_element>; ... }; // may occur multiple times
  > view <string> [ <class> ] { }; // may occur multiple times
  > options { $1 };
  > EOF
  > }
  $ write_options 'recursion <boolean>;'
  $ echo 'zone <string> [ <class> ] { type primary; };' > doc/misc/primary.zoneopt
  $ polyglot inventory --host bind --source . > before
  $ grep '"version"' before
    "version": "9.20.31",
  $ polyglot inspect --host bind --source .
  polyglot: BIND generation requires --descriptors from the matching library
  [1]

A changed argument shape and a new clause are separate observations.

  $ write_options 'recursion ( yes | no ); port <integer>;'
  $ polyglot inventory --host bind --source . > after
  $ polyglot diff before after > report
  $ grep '"name":' report
        "name": "port",
        "name": "recursion",
  $ polyglot diff after after | grep '"changed":'
    "changed": [],

Changes to integer parsing are visible before publication.

  $ echo '*uip = (uint8_t)r;' > lib/isc/parseint.c
  $ polyglot inventory --host bind --source . > changed
  $ polyglot diff after changed | grep '"name":'
        "name": "lib/isc/parseint.c",

Reject incomplete or incompatible descriptors.

  $ echo '{"version":"9.20.32","clauses":[]}' > descriptors
  $ polyglot inventory --host bind --source . --descriptors descriptors
  polyglot: BIND descriptor version 9.20.32 differs from source 9.20.31
  [1]
  $ name='{"name":"name","type":"string","codec":"string","flags":[],"choices":[],"fields":[],"syntax":""}'
  $ class='{"name":"class","type":"optional_class","codec":"other","flags":[],"choices":[],"fields":[],"syntax":"[ <class> ]"}'
  $ zone='{"name":"options","type":"zoneopts","codec":"zone-map","flags":[],"choices":[],"fields":[],"syntax":""}'
  $ cat > descriptors <<EOF
  > {"version":"9.20.31","clauses":[
  >   {"scope":"named","name":"options","type":"options","codec":"map","flags":[],"choices":[],"fields":[],"syntax":""},
  >   {"scope":"named","name":"acl","type":"acl","codec":"tuple","flags":["multi"],"choices":[],"syntax":"","fields":[
  >     $name,{"name":"value","type":"bracketed_aml","codec":"aml","flags":[],"choices":[],"syntax":"","fields":[
  >       {"name":"item","type":"address_match_element","codec":"other","flags":[],"choices":[],"fields":[],"syntax":"<address_match_element>"}]}]},
  >   {"scope":"named","name":"view","type":"view","codec":"tuple","flags":["multi"],"choices":[],"syntax":"","fields":[
  >     $name,$class,{"name":"options","type":"view","codec":"map","flags":[],"choices":[],"fields":[],"syntax":""}]},
  >   {"scope":"named","name":"zone","type":"zone","codec":"tuple","flags":["multi","nodoc"],"choices":[],"syntax":"","fields":[$name,$class,$zone]},
  >   {"scope":"view","name":"zone","type":"zone","codec":"tuple","flags":["multi","nodoc"],"choices":[],"syntax":"","fields":[$name,$class,$zone]},
  >   {"scope":"options","name":"port","type":"uint32","codec":"uint32","flags":[],"choices":[],"fields":[],"syntax":""},
  >   {"scope":"zone.primary","name":"type","type":"zonetype","codec":"enum","flags":[],"choices":["primary"],"fields":[],"syntax":""}
  > ]}
  > EOF
  $ polyglot inventory --host bind --source . --descriptors descriptors
  polyglot: missing BIND descriptor for options.recursion
  [1]
  $ write_options 'port <integer>;'
  $ polyglot inventory --host bind --source . --descriptors descriptors > configured
  $ sed 's/\["primary"\]/[]/' descriptors > incomplete
  $ polyglot inventory --host bind --source . --descriptors incomplete
  polyglot: zone.primary.type: invalid BIND descriptor for enum
  [1]
  $ write_options ''
  $ polyglot inventory --host bind --source . --descriptors descriptors
  polyglot: missing BIND export for options.port
  [1]
  $ polyglot inventory --host bird --source . --descriptors descriptors
  polyglot: --descriptors requires --host bind
  [1]

Published schemas have their own comparison domain.

  $ polyglot diff before schema.json
  polyglot: compare two inventories, two schemas or two inspection reports
  [1]
  $ sed 's/"kind": "word"/"kind": "ip", "family": 4/' schema.json > new.json
  $ polyglot diff schema.json new.json | grep '"kind": "form"'
        "kind": "form",

Comparing syntax does not require the profile's scheduler inputs.

  $ sed 's/"demo"/"bird"/; s/main/root/g' schema.json > partial
  $ polyglot diff partial partial | grep '"changed":'
    "changed": [],
  $ polyglot generate --schema partial --target nix --out absent
  polyglot: missing BIRD scheduler input root.protocol-device
  [1]

A saved inspection retains paths chosen by the publishing compiler.

  $ polyglot inspect --schema schema.json > published
  $ sed 's/"path": \[ "item" \]/"path": [ "former" ]/' published > older
  $ polyglot diff older published | grep '"kind": "projection"'
        "kind": "projection",

A changed source link is visible even if the option paths agree.

  $ sed 's/"files":/"url": "https:\/\/example.org", "files":/' schema.json > linked.json
  $ polyglot inspect --schema linked.json > linked
  $ polyglot diff published linked | grep '"kind": "inspection"'
        "kind": "inspection",

Source inspections include a denominator that is absent from a saved schema.

  $ sed '1s/^{/{ "alternatives": [],/' published > from-source
  $ polyglot diff published from-source
  polyglot: compare two source inspections or two schema inspections
  [1]
