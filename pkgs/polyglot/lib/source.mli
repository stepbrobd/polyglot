type t

val create : string -> t
val check_path : string -> unit
val read : t -> string -> string
val digest : string -> string
val files : t -> (string * string) list
val fail : ('a, unit, string, 'b) format4 -> 'a
val protect : (unit -> 'a) -> ('a, string) result
