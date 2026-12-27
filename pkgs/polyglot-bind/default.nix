{ lib, pkgsFinal, polyglot }:

let
  inherit (pkgsFinal) bind;
  descriptors = pkgsFinal.runCommandCC "bind-${bind.version}-descriptors.json"
    {
      buildInputs = [ bind.dev bind.lib ];
      nativeBuildInputs = [ bind pkgsFinal.jq ];
    } ''
    # the installed BIND headers omit the configure results for libc string functions
    $CC -std=gnu11 ${lib.optionalString pkgsFinal.stdenv.hostPlatform.isDarwin "-DHAVE_STRLCPY -DHAVE_STRLCAT"} \
      ${../polyglot/hosts/bind/probe/descriptors.c} -lisccfg -o descriptors
    version=$(named-checkconf -v)
    test "$version" = "${bind.version}"
    ./descriptors > clauses.tsv
    jq -Rn --arg version "$version" '
      def descriptor:
        split("\t") as $d |
        {name: $d[1], type: $d[3], codec: $d[4], syntax: $d[6], choices: $d[7:],
         fields: [range($d[5] | tonumber) | input | descriptor]};
      {version: $version, clauses: [
        inputs | split("\t") as $d |
        {scope: $d[0], flags: ($d[2] | split(","))} + descriptor
      ]}
    ' clauses.tsv > "$out"
  '';
in
import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot descriptors;
  host = "bind";
  package = bind;
  scope = "zone.primary";
  src = pkgsFinal.applyPatches {
    inherit (bind) src;
    patches = bind.patches or [ ];
  };
  nativeInstallCheckInputs = [ pkgsFinal.python3 ];
  postInstallCheck = ''
    source ${../polyglot/test/bind/check.sh}
  '';
}
