type t = Yojson.Safe.t
type fields = (string * t) list

val mismatch : string -> string -> t -> 'a
val string : string -> t -> string
val int : string -> t -> int
val bool : string -> t -> bool
val int64 : string -> t -> int64
val list : string -> t -> t list
val fields : string -> t -> fields
val get : string -> fields -> string -> t
val exact : string -> string list -> fields -> unit
val record : ?defaults:fields -> string -> string list -> t -> string -> t
val read : string -> (t, string) result
val encode : t -> string
