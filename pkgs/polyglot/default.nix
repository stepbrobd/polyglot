{ lib
, buildDunePackage
, rocq-core
, rocqPackages
}:

buildDunePackage {
  pname = "polyglot";
  version = with lib; pipe ./dune-project [
    readFile
    (match ".*\\(version ([^\n]+)\\).*")
    head
  ];

  src = lib.fileset.toSource {
    root = ../../.;
    fileset = lib.fileset.unions [
      ../../dune-project
      ../../dune-workspace
      ./dune-project
      ./bin
      ./lib
      ./theories
      ./test
    ];
  };

  env.DUNE_CACHE = "disabled";
  nativeBuildInputs = [ rocq-core ];
  buildInputs = [ rocq-core rocqPackages.stdlib ];
  doCheck = true;
  meta = {
    description = "Trying to speak many configuration languages";
    license = lib.licenses.mit;
    mainProgram = "polyglot";
  };
}
