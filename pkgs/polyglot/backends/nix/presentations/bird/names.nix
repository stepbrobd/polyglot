{ lib }:
rec {
  # these forms can declare names that the document does not show
  opaque = entries: builtins.filter
    (form: builtins.elem form [ "root.include" "root.declarations" "root.splice" ])
    (map (entry: entry.form) entries);

  # an opaque form can take a generated name first
  generated = entries: if opaque entries != [ ] then [ ] else allocate entries;

  allocate = entries:
    let
      rows = lib.imap0 (index: entry: { inherit index entry; }) entries;
      owners = builtins.listToAttrs (lib.concatMap
        ({ index, entry }: lib.optional (entry.args ? name) (lib.nameValuePair entry.args.name index))
        rows);
      anonymous = builtins.filter (row: lib.hasPrefix "root.anonymous-" row.entry.form) rows;

      # BIRD tries the next counter value until the name is free at this position
      step = { key, position, counters, ... }:
        if position == builtins.length anonymous then [ ] else
        let
          row = builtins.elemAt anonymous position;
          prefix = lib.last (lib.splitString "-" row.entry.form);
          n = (counters.${prefix} or 0) + 1;
          name = "${prefix}${toString n}";
          owner = owners.${name} or null;
        in
        assert owner == null || owner < row.index || throw "${row.entry.form} would take the name ${name}";
        [{
          key = key + 1;
          counters = counters // { ${prefix} = n; };
          position = if owner == null then position + 1 else position;
          index = if owner == null then row.index else null;
          inherit name;
        }];
    in
    builtins.filter (row: row.index != null) (builtins.genericClosure {
      startSet = [{ key = 0; position = 0; counters = { }; index = null; }];
      operator = step;
    });
}
