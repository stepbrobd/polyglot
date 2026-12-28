open Polyglot

val claims : Schema.candidate -> Json.t
val counts : Schema.scope -> Json.fields

val facts
  :  service:string list option
  -> Polyglot_nix.Plan.t
  -> Schema.scope
  -> Schema.form
  -> Json.fields

val exclusion : Schema.exclusion -> Json.t
