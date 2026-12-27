{ lib, pkgsFinal, polyglot, host, scope }:

let
  runtime = import ../backends/nix/runtime.nix;
  checked = ../../../generated + "/${host}/schema.json";
  schema = lib.importJSON checked;
  renders = import (./. + "/${host}/renders.nix") { inherit lib runtime schema; };
  platform = pkgsFinal.stdenv.hostPlatform;
  files = import ./nixos {
    nixpkgs = pkgsFinal.path;
    system = platform.system;
    modules = (import ../../../modules/flake/modules.nix { inherit lib; }).flake.nixosModules;
  };
in
assert import ./nix { inherit lib runtime; };
{
  nativeBuildInputs = [ polyglot polyglot.tests pkgsFinal.jq ];
  installPhase = ''
    runHook preInstall
    polyglot generate --host ${host} --source . --target nixos --out "$TMPDIR/module"
    mkdir -p "$out"
    cp -R "$TMPDIR/module/." "$out/"
    diff -u ${checked} "$out/schema.json"
    polyglot generate --schema "$out/schema.json" --target nixos --out "$TMPDIR/reloaded"
    diff -r "$out" "$TMPDIR/reloaded"
    diff -u ${../backends/nix/runtime.nix} "$out/runtime.nix"
    diff -u ${../bindings/nixos + "/${host}/binding.nix"} "$out/binding.nix"

    polyglot generate --host ${host} --source . --scope ${scope} --target nix --out "$out/${scope}"
    polyglot generate --schema "$out/schema.json" --scope ${scope} --target nix --out "$TMPDIR/library"
    diff -r "$out/${scope}" "$TMPDIR/library"
    polyglot inspect --schema "$out/schema.json" > "$out/inventory.json"
    polyglot generate --host ${host} --source . --target docs --out "$TMPDIR/manual"
    polyglot generate --schema "$out/schema.json" --target docs --out "$out/docs"
    diff -r "$out/docs" "$TMPDIR/manual"

    check_${host} "$out/schema.json" ${pkgsFinal.writeText "${host}-renders.json" (builtins.toJSON renders)}
    ${lib.optionalString platform.isLinux ''
      test -s ${files.${host}}
    ''}

    # check stale evidence using edits inside the disposable build tree
    expectRejection() {
      if polyglot inspect --host ${host} --source . > /dev/null 2> "$TMPDIR/rejected"; then
        echo "accepted stale evidence, expected $1" >&2
        exit 1
      fi
      grep -F "$1" "$TMPDIR/rejected"
    }

    runHook postInstall
  '';
}
