Source and saved schema routes are mutually exclusive

  $ polyglot inspect
  polyglot: provide either --host and --source together or --schema alone
  [1]
  $ polyglot inspect --schema schema.json --host bind --source .
  polyglot: provide either --host and --source together or --schema alone
  [1]

A generated library can move and supply the next invocation

  $ polyglot generate --schema schema.json --target nix --out generated/lib
  $ mv generated/lib moved
  $ test -s moved/runtime.nix
  $ test -s moved/default.nix
  $ polyglot generate --schema moved/schema.json --target schema --out copy
  $ diff moved/schema.json copy/schema.json
  $ polyglot generate --schema copy/schema.json --target docs --out manual
  $ grep '"missing": 1' manual/options.json
        "missing": 1
  $ echo '{"scope":"main","items":[{"form":"main.item","args":{"value":"x"}}]}' > values
  $ polyglot render --schema moved/schema.json --values values
  item x;

Invalid values and failed generations leave no partial output

  $ echo '{"scope":"main","items":[{"form":"main.item","args":{"value":"x;"} }]}' > values
  $ polyglot render --schema schema.json --values values
  polyglot: items[0].main.item.value expected an unquoted word, got "x;"
  [1]
  $ polyglot generate --schema schema.json --target nixos --out none
  polyglot: no NixOS binding for demo scope main
  [1]
  $ test ! -e none
  $ polyglot generate --schema schema.json --target nix --scope typo --out none
  polyglot: unknown scope "typo" in demo
  [1]
  $ test ! -e none
  $ polyglot generate --schema schema.json --target schema --out moved
  polyglot: expected an empty output directory, got "moved"
  [1]
  $ diff moved/schema.json copy/schema.json
