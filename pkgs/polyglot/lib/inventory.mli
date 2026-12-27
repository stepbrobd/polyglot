(** Observations before projection. A precise count of entries is not a
    completeness claim about the language recognized by the host. *)
type t

type entry

(** Origins retain the order of the corresponding occurrences in [facts]. *)
val entry
  :  ?origins:Schema.origin list
  -> kind:string
  -> scope:string
  -> string
  -> Json.fields
  -> entry

val make : host:string -> version:string -> features:string list -> entry list -> t

val of_schema
  :  projection:(Schema.scope -> Schema.form -> Json.fields)
  -> Schema.t
  -> (t, string) result

val encode : t -> Json.t
val decode : Json.t -> (t, string) result
val diff : t -> t -> (Json.t, string) result
