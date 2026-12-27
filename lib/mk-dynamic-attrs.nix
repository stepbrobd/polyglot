{ lib }:

{ dir, fun }:

let
  inherit (lib) attrNames filter genAttrs readDir;

  entries = readDir dir;

  dirs = filter (name: entries.${name} == "directory") (attrNames entries);
in
genAttrs dirs fun
