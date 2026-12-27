Evidence is available before a release passes the schema recipe.

  $ mkdir -p doc/misc lib/isccfg/include/isccfg lib/isc
  $ touch lib/isc/lex.c lib/isc/parseint.c
  $ touch lib/isccfg/check.c lib/isccfg/namedconf.c lib/isccfg/parser.c
  $ touch lib/isccfg/include/isccfg/check.h lib/isccfg/include/isccfg/grammar.h
  $ cat > configure.ac <<'EOF'
  > m4_define([bind_VERSION_MAJOR], 9)dnl
  > m4_define([bind_VERSION_MINOR], 20)dnl
  > m4_define([bind_VERSION_PATCH], 31)dnl
  > m4_define([bind_VERSION_EXTRA], )dnl
  > EOF
  $ echo 'options { recursion <boolean>; };' > doc/misc/options
  $ echo 'zone <string> [ <class> ] { type primary; };' > doc/misc/primary.zoneopt
  $ polyglot inventory --host bind --source . > before
  $ grep '"version"' before
    "version": "9.20.31",
  $ polyglot inspect --host bind --source .
  polyglot: BIND generation requires --descriptors from the matching library
  [1]

A changed argument shape and a new clause are separate observations.

  $ echo 'options { recursion ( yes | no ); port <integer>; };' > doc/misc/options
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
  $ cat > descriptors <<'EOF'
  > {"version":"9.20.31","clauses":[
  >   {"scope":"named","name":"options","type":"options","codec":"other","flags":[],"choices":[]},
  >   {"scope":"options","name":"port","type":"uint32","codec":"uint32","flags":[],"choices":[]},
  >   {"scope":"zone.primary","name":"type","type":"zonetype","codec":"enum","flags":[],"choices":["primary"]}
  > ]}
  > EOF
  $ polyglot inventory --host bind --source . --descriptors descriptors
  polyglot: missing BIND descriptor for options.recursion
  [1]
  $ echo 'options { port <integer>; };' > doc/misc/options
  $ polyglot inventory --host bind --source . --descriptors descriptors > configured
  $ sed 's/\["primary"\]/[]/' descriptors > incomplete
  $ polyglot inventory --host bind --source . --descriptors incomplete
  polyglot: zone.primary.type: invalid BIND descriptor for enum
  [1]
  $ echo 'options { };' > doc/misc/options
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
  $ sed 's/"kind": "word"/"kind": "ipv4"/' schema.json > new.json
  $ polyglot diff schema.json new.json | grep '"kind": "form"'
        "kind": "form",

A saved inspection retains paths chosen by the publishing compiler.

  $ polyglot inspect --schema schema.json > published
  $ sed 's/"local_path": \[ "item" \]/"local_path": [ "former" ]/' published > older
  $ polyglot diff older published | grep '"kind": "projection"'
        "kind": "projection",
