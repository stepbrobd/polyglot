{ lib, pkgsFinal, polyglot, host, scope, evidence, name ? host, descriptors ? null }:

let
  source = "--host ${name} --source ." + lib.optionalString (descriptors != null) " --descriptors ${descriptors}";
  plan = ../../../generated + "/${name}/nix.json";
  runtime = args: import ../backends/nix (args // { plan = lib.importJSON plan; });
  checked = ../../../generated + "/${name}/schema.json";
  schema = lib.importJSON checked;
  families = import ./families { inherit lib runtime schema name; };
  renders = import (./. + "/${host}/renders.nix") { inherit lib runtime schema; };
  platform = pkgsFinal.stdenv.hostPlatform;
  options = (lib.evalModules {
    modules = [{ options.services.${host}.settings = (runtime { inherit lib schema; service = true; }).settings; }];
  }).options;
  docs = lib.listToAttrs (map (o: lib.nameValuePair o.name o.description)
    (lib.optionAttrSetToDocList options));
  files = import ./nixos {
    nixpkgs = pkgsFinal.path;
    system = platform.system;
    modules = (import ../../../modules/flake/modules.nix { inherit lib; }).flake.nixosModules;
  };
in
assert import ./nix { inherit lib; };
{
  nativeBuildInputs = [ polyglot polyglot.tests pkgsFinal.jq ];
  installPhase = ''
    runHook preInstall
    polyglot generate ${source} --target nixos --out "$TMPDIR/module"
    mkdir -p "$out"
    cp -R "$TMPDIR/module/." "$out/"
    diff -u ${checked} "$out/schema.json"
    diff -u ${plan} "$out/nix.json"
    polyglot generate --schema "$out/schema.json" --target nixos --out "$TMPDIR/reloaded"
    diff -r "$out" "$TMPDIR/reloaded"
    diff -u ${../backends/nix/runtime.nix} "$out/runtime.nix"
    ${lib.optionalString (host == "bird") ''
      diff -u ${../backends/nix/presentations/bird/default.nix} "$out/bird.nix"
      diff -u ${../backends/nix/presentations/bird/resolve.nix} "$out/resolve.nix"
    ''}
    ${lib.optionalString (schema ? program) ''
      diff -u ${../backends/nix/program.nix} "$out/program.nix"
    ''}
    diff -u ${../bindings/nixos + "/${host}/binding.nix"} "$out/binding.nix"

    polyglot generate ${source} --scope ${scope} --target nix --out "$out/${scope}"
    polyglot generate --schema "$out/schema.json" --scope ${scope} --target nix --out "$TMPDIR/library"
    diff -r "$out/${scope}" "$TMPDIR/library"
    cp ${evidence} "$out/evidence.json"
    # the pre-generation inventory must also cover the C dependencies of the published schema
    jq -e --slurpfile inventory "$out/evidence.json" '
      ($inventory[0].entries | map(select(.kind == "source") | {key: .name, value: .facts.sha256}) | from_entries) as $files |
      all(.files | to_entries[] | select(.key | (endswith(".c") or endswith(".h")) and (startswith("obj/") | not)); $files[.key] == .value)
    ' "$out/schema.json"
    polyglot inspect --schema "$out/schema.json" > "$out/inventory.json"
    jq -e --slurpfile docs ${pkgsFinal.writeText "${name}-paths.json" (builtins.toJSON docs)} '
      all(.trace[]; .id as $id |
        if .nixos.status == "generated" then
          (.nixos.paths | length) > 0 and
          all(.nixos.paths[]; (join(".")) as $path |
            ($docs[0][$path] // "") | contains("`" + $id + "`"))
        else .nixos.paths == [] end)
    ' "$out/inventory.json"
    polyglot generate ${source} --target docs --out "$TMPDIR/manual"
    polyglot generate --schema "$out/schema.json" --target docs --out "$out/docs"
    diff -r "$out/docs" "$TMPDIR/manual"

    check_families "$out/schema.json" ${name} ${pkgsFinal.writeText "${name}-families.json" (builtins.toJSON families)} > "$out/families.tsv"
    check_${host} "$out/schema.json" ${pkgsFinal.writeText "${host}-renders.json" (builtins.toJSON renders)}
    ${lib.optionalString platform.isLinux ''
      ${lib.concatMapStringsSep "\n" (file: "test -s ${file}") (lib.toList files.${name})}
    ''}

    # check stale evidence using edits inside the disposable build tree
    expectRejection() {
      if polyglot inspect ${source} > /dev/null 2> "$TMPDIR/rejected"; then
        echo "accepted stale evidence, expected $1" >&2
        exit 1
      fi
      cat "$TMPDIR/rejected"
      grep -qF "$1" "$TMPDIR/rejected"
    }

    runHook postInstall
  '';
}
