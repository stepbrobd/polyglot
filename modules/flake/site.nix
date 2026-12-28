{ inputs, lib, ... }:

let
  profiles = import ../../lib/polyglot.nix { inherit lib; };
  names = { bind = "BIND"; bird = "BIRD"; caddy = "Caddy"; nginx = "nginx"; openntpd = "OpenNTPD"; };
  title = { schema, ... }: "${names.${schema.host.name}} ${schema.host.version}";
in
{
  perSystem = { inputs', pkgs, ... }:
    let
      modulesPath = "${inputs.nixpkgs}/nixos/modules";
      # leave out the options of the stock module and changes to them
      own = option: option.description or null != null
        && !lib.any (file: lib.hasPrefix modulesPath (toString file)) option.declarations;

      documented = lib.mapAttrs
        (_: { nixosModule, schema, ... }@profile:
          let
            inherit (schema.host) name;
            evaluated = lib.evalModules {
              modules = [ nixosModule { _module.check = false; } ];
              specialArgs = { inherit pkgs modulesPath; };
            };
            options.services.${name} = evaluated.options.services.${name};
          in
          {
            inherit options name;
            title = title profile;
            types = lib.listToAttrs (map (option: lib.nameValuePair option.name option.type)
              (builtins.filter own (lib.optionAttrSetToDocList options)));
          })
        profiles;

      describe = profile: option:
        let
          # two releases of a host share the paths of their options
          releases = builtins.filter (other: other.name == profile.name && other.title != profile.title)
            (builtins.attrValues documented);
          missing = builtins.filter (other: !other.types ? ${option.name}) releases;
          # an option below a declaration without a name
          unnamed = builtins.match "(.*[.]settings)[.]anonymous[.]([a-z]+[.][a-z]+)([.][*])?([.].*)" option.name;
          named = "${builtins.elemAt unnamed 0}.${builtins.elemAt unnamed 1}.<name>${builtins.elemAt unnamed 3}";
          changed = builtins.filter (other: other.types.${option.name} or option.type != option.type) releases;
        in
        option // {
          description = lib.concatMapStrings (other: "**Not in ${other.title}.**\n\n") missing
          + lib.optionalString (unnamed != null) "For a declaration without a name. Otherwise use `${named}`.\n\n"
          + option.description
          + lib.concatMapStrings (other: "\n\nType in ${other.title}: `${other.types.${option.name}}`") changed;
          # the description links to the source of the host
          declarations = [ "pkgs/polyglot/bindings/nixos/${profile.name}/binding.nix" ];
        };
    in
    {
      # a searchable list of every option, with one scope for each host release and target
      packages.site = inputs'.search.packages.mkMultiSearch {
        baseHref = "/polyglot/";
        title = "Polyglot";
        scopes = lib.mapAttrsToList
          (_: profile: {
            name = "NixOS: ${profile.title}";
            optionsJSON = (pkgs.nixosOptionsDoc {
              inherit (profile) options;
              transformOptions = option: if own option then describe profile option else option // { visible = false; };
            }).optionsJSON + "/share/doc/nixos/options.json";
            urlPrefix = "https://github.com/stepbrobd/polyglot/blob/master/";
          })
          documented;
      };
    };
}
