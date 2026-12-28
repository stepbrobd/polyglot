{ pkgs, directory, daemon ? pkgs.openntpd }:
let
  inherit (pkgs) lib;
  api = import directory { inherit lib; };
  rows = lib.importJSON (directory + "/cases.json");
  same = row:
    let result = api.eval [{ settings.file = row.tree; }]; in
    result.document == row.document && result.text == row.text;
  bad = tree: !(builtins.tryEval (builtins.deepSeq (api.render { file = tree; }) true)).success;
  check = expected: row: ''
    printf %s ${lib.escapeShellArg row.text} > input
    status=0
    ${daemon}/bin/ntpd -n -f "$PWD/input" > log 2>&1 || status=$?
    test "$status" = ${toString expected} || { cat log >&2; exit 1; }
    ${lib.optionalString (expected == 0) "grep -Fxq 'configuration OK' log"}
  '';
in
assert lib.all same (rows.accepted ++ rows.deferred);
assert lib.all bad rows.invalid;
pkgs.runCommand "openntpd-transfer" { } ''
  ${lib.concatMapStrings (check 0) rows.accepted}
  ${lib.concatMapStrings (check 1) rows.deferred}
  touch "$out"
''
