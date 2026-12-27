(** match the release exports against the configured library *)
val read
  :  configured:Polyglot.Json.t
  -> string
  -> (Polyglot.Schema.candidate, string) result
