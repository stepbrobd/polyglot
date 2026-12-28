# Child tuples follow their parent in the probe's output.
def descriptor:
  split("\t") as $d |
  {flags: ($d[2] | split(",")), name: $d[1], type: $d[3], codec: $d[4], syntax: $d[6], choices: $d[7:],
   fields: [range($d[5] | tonumber) | input | descriptor]};

{
  version: $version,
  source: {files: ($sources | split("\n")[:-1] | map(split("  ") | {key: .[1], value: .[0]}) | from_entries)},
  ports: ($ports | split("\n")[:-1] | map(split("\t") |
    {key: .[0], value: {exact: (.[-1] | tonumber), rejected: (.[1:-1] | map(tonumber))}}) | from_entries),
  clauses: [inputs | split("\t") as $d | {scope: $d[0]} + descriptor]
}
