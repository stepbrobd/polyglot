{ lib
, pkgsFinal
, polyglot
, host
, name ? host
, package
, src
, descriptors ? null
}:

let
  fixture = import (./. + "/${host}") { inherit pkgsFinal name package src; };
  inherit (fixture) scope;
  option = fixture.option or "settings";
  source = dir: "--host ${name} --source ${dir}" + lib.optionalString (descriptors != null) " --descriptors ${descriptors}";
  # keep the pre-generation inventory available when a candidate fails review
  evidence = pkgsFinal.runCommand "polyglot-${name}-evidence-${package.version}" { nativeBuildInputs = [ polyglot ]; } ''
    polyglot inventory ${source src} > "$out"
  '';
  planFile = ../../../generated + "/${name}/nix.json";
  plan = lib.importJSON planFile;
  runtime = args: import ../backends/nix (args // { inherit plan; });
  checked = ../../../generated + "/${name}/schema.json";
  schema = lib.importJSON checked;
  families = import ./families { inherit lib runtime schema name; };
  renders = import (./. + "/${host}/renders.nix") { inherit lib runtime schema; };
  platform = pkgsFinal.stdenv.hostPlatform;
  options = (lib.evalModules {
    modules = [{ options.services.${host}.${option} = (runtime { inherit lib schema; service = true; }).settings; }];
  }).options;
  docs = lib.listToAttrs (map (o: lib.nameValuePair (builtins.toJSON o.loc) o.description)
    (lib.optionAttrSetToDocList options));
  files = import ./nixos {
    nixpkgs = pkgsFinal.path;
    system = platform.system;
    inherit host name option;
    module = (import ../../../modules/flake/modules.nix { inherit lib; }).flake.nixosModules.${name};
  };
in
pkgsFinal.stdenvNoCC.mkDerivation {
  pname = "polyglot-${name}";
  inherit (package) version;
  inherit src;
  passthru = { inherit evidence; } // lib.optionalAttrs (descriptors != null) { inherit descriptors; };
  dontUpdateAutotoolsGnuConfigScripts = true;
  dontConfigure = true;
  dontBuild = true;
  nativeBuildInputs = [ polyglot ];
  installPhase = ''
    runHook preInstall
    polyglot generate ${source "."} --target nixos --out "$TMPDIR/module"
    mv "$TMPDIR/module" "$out"
    polyglot generate --schema "$out/schema.json" --target docs --out "$out/docs"
    polyglot inspect ${source "."} > "$out/inventory.json"
    cp ${evidence} "$out/evidence.json"
    ${lib.optionalString (descriptors != null) ''cp ${descriptors} "$out/descriptors.json"''}
    runHook postInstall
  '';

  doInstallCheck = true;
  nativeInstallCheckInputs = [ polyglot.tests pkgsFinal.jq package ] ++ fixture.inputs;
  installCheckPhase = assert schema.host.name == host; assert import ./nix { inherit lib; }; ''
    runHook preInstallCheck
    diff -u ${checked} "$out/schema.json"
    diff -u ${planFile} "$out/nix.json"
    # object key order has no meaning in the saved schema
    jq -S . "$out/schema.json" > "$TMPDIR/sorted.json"
    polyglot generate --schema "$TMPDIR/sorted.json" --target nixos --out "$TMPDIR/reloaded"
    polyglot generate ${source "."} --target docs --out "$TMPDIR/reloaded/docs"
    diff -r --exclude=evidence.json --exclude=inventory.json --exclude=descriptors.json "$out" "$TMPDIR/reloaded"
    polyglot generate --schema "$out/schema.json" --scope ${scope} --target nix --out "$TMPDIR/selected"
    polyglot generate ${source "."} --scope ${scope} --target nix --out "$TMPDIR/direct"
    diff -r "$TMPDIR/selected" "$TMPDIR/direct"
    polyglot generate --schema "$out/schema.json" --target nix --out "$TMPDIR/standalone"
    diff -u "$TMPDIR/standalone/default.nix" "$out/lib.nix"
    diff -u ${../backends/nix/runtime.nix} "$out/runtime.nix"
    ${lib.optionalString (plan.${schema.root} ? resolve) ''
      diff -u ${../backends/nix/presentations + "/${host}/resolve.nix"} "$out/resolve.nix"
    ''}
    ${lib.optionalString (schema ? program) ''
      diff -u ${../backends/nix/program.nix} "$out/program.nix"
    ''}
    ${lib.optionalString (schema ? grammar) ''
      diff -u ${../backends/nix/syntax.nix} "$out/syntax.nix"
      diff -u ${../backends/nix/constructors.nix} "$out/constructors.nix"
    ''}
    diff -u ${../bindings/nixos + "/${host}/binding.nix"} "$out/binding.nix"

    # field names are single words. Keys of maps are host data
    jq -e --slurpfile plan "$out/nix.json" '
      def fields($map):
        if type == "object" then all(to_entries[];
          .key as $k |
          ($map or ($k | test("^[a-z]+$"))) and
          (.value | fields(($map | not) and
            (["scopes","fields","files","operators","exits","attributes","tokens","rules"] | index($k) != null))))
        elif type == "array" then all(.[]; fields(false))
        else . != null end;
      fields(false) and ($plan[0] | fields(true)) and
      all(.scopes[][]; (.origins | length) == (.origins | unique | length))
    ' "$out/schema.json"

    jq -se --slurpfile plan "$out/nix.json" '
      ($plan[0] | map_values(del(.fields) | select(. != {}))) as $extras |
      all(.[]; if $extras == {} then has("nix") | not else .nix == $extras end)
    ' "$out/inventory.json" "$out/docs/options.json"

    # the projection must account for the original occurrences, including duplicate shapes
    jq -e --slurpfile evidence "$out/evidence.json" '
      def ordered: sort_by(.kind,.scope,.name);
      .trace as $trace |
      ($evidence[0].entries | map(select(.kind == "production" or .kind == "clause" or .kind == "directive" or .kind == "option" or .kind == "callback")) | ordered) ==
        (.alternatives | map(del(.facts.projection)) | ordered) and
      all(.alternatives[].facts.projection;
        if .status == "outside" or .status == "gap" then (.reason | length > 0) and .forms == []
        else (.forms | length > 0) and all(.forms[]; . as $id | $trace | has($id)) end)
    ' "$out/inventory.json"

    # the pre-generation inventory must also cover the C dependencies of the published schema
    jq -e --slurpfile inventory "$out/evidence.json" '
      ($inventory[0].entries | map(select(.kind == "source") | {key: .name, value: .facts.sha256}) | from_entries) as $files |
      all(.source.files | to_entries[] | select(.key | (endswith(".c") or endswith(".h")) and (startswith("obj/") | not)); $files[.key] == .value)
    ' "$out/schema.json"
    jq -e --slurpfile docs ${pkgsFinal.writeText "${name}-paths.json" (builtins.toJSON docs)} '
      all(.trace | to_entries[]; .key as $id | .value |
        if .nixos.status == "generated" then
          (.nixos.paths | length) > 0 and
          all(.nixos.paths[]; tojson as $path |
            ($docs[0][$path] // "") | contains("`" + $id + "`"))
        else .nixos.paths == [] end)
    ' "$out/inventory.json"

    ${lib.optionalString (fixture.families or false) ''
      check_families "$out/schema.json" ${name} ${pkgsFinal.writeText "${name}-families.json" (builtins.toJSON families)} > "$out/families.tsv"
    ''}
    renders=${pkgsFinal.writeText "${host}-renders.json" (builtins.toJSON renders)}
    check_${host} "$out/schema.json" "$renders"
    ${lib.optionalString platform.isLinux ''
      ${lib.concatMapStringsSep "\n" (file: "test -s ${file}") (lib.toList files)}
    ''}

    expectFailure() {
      local message="$1"
      shift
      if "$@" > "$TMPDIR/rejected" 2>&1; then
        echo "expected rejection: $message" >&2
        exit 1
      fi
      grep -F "$message" "$TMPDIR/rejected" || { cat "$TMPDIR/rejected" >&2; exit 1; }
    }
    expectRejection() {
      expectFailure "$1" polyglot inspect ${source "."}
    }
    rejectReplacement() {
      cp "$1" "$TMPDIR/original"
      substituteInPlace "$1" --replace-fail "$2" "$3"
      expectRejection "$4"
      mv "$TMPDIR/original" "$1"
    }
    runHook postInstallCheck
  '';

  postInstallCheck = ''
    ${fixture.setup or ""}
    source ${./. + "/${host}/check.sh"}
  '';

  meta = {
    description = "Generated ${lib.toUpper host} settings and their native configuration checks";
    inherit (package.meta) platforms;
  };
}
