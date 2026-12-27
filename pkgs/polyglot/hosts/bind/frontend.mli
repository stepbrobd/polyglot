(** read the BIND 9.20.32 release tree without running its build scripts *)
val read : string -> (Polyglot.Schema.candidate, string) result
