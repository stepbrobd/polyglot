{ lib
, pkgsFinal
, ...
} @ args:

pkgsFinal.dune_3.override (lib.removeAttrs args [ "pkgsFinal" ])
