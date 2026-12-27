{ lib
, buildDunePackage
, rocq-core
, rocqPackages
, digestif
, yojson
, alcotest
, qcheck-core
, qcheck-alcotest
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
      ./hosts
      ./lib
      ./theories
      ./test
    ];
  };

  env.DUNE_CACHE = "disabled";
  nativeBuildInputs = [ rocq-core ];
  buildInputs = [ rocq-core rocqPackages.stdlib digestif yojson ];
  checkInputs = [ alcotest qcheck-core qcheck-alcotest ];
  doCheck = true;
  meta = {
    description = "Trying to speak many configuration languages";
    license = lib.licenses.mit;
    mainProgram = "polyglot";
  };
}
