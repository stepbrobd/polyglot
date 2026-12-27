{ lib }:
dir:
lib.attrNames (lib.filterAttrs
  (name: type: type == "directory" && lib.pathExists (dir + "/${name}/default.nix"))
  (lib.readDir dir))
