include module type of Schema_types

type t

val build : ?source_url:string -> ?profile:string -> int -> build
val origin : ?column:int -> ?last:int -> string -> int -> origin

val form
  :  ?identity:string
  -> ?assigns:string
  -> ?cardinality:cardinality
  -> ?docs:doc
  -> ?review:string
  -> origins:origin list
  -> string
  -> (string * kind) list
  -> piece list
  -> form

val check : candidate -> (t, string) result
val data : t -> candidate
val scope : t -> string -> scope
val select : t -> string -> (t, string) result
val form_id : scope -> form -> string
val word : string -> bool
val identifier : max_length:int -> string -> bool
