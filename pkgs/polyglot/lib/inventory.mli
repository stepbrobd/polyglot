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

(** A citation is evidence for a form. Only a constructor supplies an
    authoring path, which may still restrict the host's arguments. *)
type projection =
  | Outside of string
  | Gap of string
  | Cited of string list
  | Constructor of string list

val project : ?citations:string list -> entry -> projection -> entry
val encode_entry : entry -> Json.t
val decode_projection : known:(string -> bool) -> Json.t -> entry

val make
  :  ?files:(string * string) list
  -> host:string
  -> version:string
  -> features:string list
  -> entry list
  -> t

val file : string * string -> entry
val grammar : Schema.grammar -> entry list
val of_schema : Schema.t -> (t, string) result
val encode : t -> Json.t
val decode : Json.t -> (t, string) result
val diff : t -> t -> (Json.t, string) result
