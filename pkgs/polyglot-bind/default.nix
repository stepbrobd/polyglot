{ lib, pkgsFinal, polyglot }:

let
  inherit (pkgsFinal) bind;
  src = pkgsFinal.applyPatches {
    inherit (bind) src;
    patches = bind.patches or [ ];
  };
  probe = ../polyglot/hosts/bind/probe;
  descriptors = pkgsFinal.runCommandCC "bind-${bind.version}-descriptors.json"
    {
      buildInputs = [ bind.dev bind.lib ] ++ bind.buildInputs;
      nativeBuildInputs = [ bind pkgsFinal.jq ];
    } ''
    # the installed BIND headers omit the configure results for libc string functions
    flags=(-std=gnu11 ${lib.optionalString pkgsFinal.stdenv.hostPlatform.isDarwin "-DHAVE_STRLCPY -DHAVE_STRLCAT"})
    $CC "''${flags[@]}" ${probe}/descriptors.c -lisccfg -o descriptors
    version=$(named-checkconf -v)
    test "$version" = "${bind.version}"
    ./descriptors > clauses.tsv
    (cd ${src} && xargs sha256sum < ${probe}/sources) > sources
    jq -Rn --arg version "$version" --rawfile sources sources \
      -f ${probe}/descriptors.jq clauses.tsv > "$out"
  '';
in
import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot descriptors src;
  host = "bind";
  package = bind;
}
