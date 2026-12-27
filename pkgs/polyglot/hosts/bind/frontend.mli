(** match the release exports against the configured library *)
val read : descriptors:string -> string -> (Polyglot.Schema.candidate, string) result
