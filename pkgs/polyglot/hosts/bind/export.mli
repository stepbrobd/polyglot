type scope =
  | Named
  | Options
  | View
  | Zone of string
  | Nested of string

val id : scope -> string
val path : scope -> string
val zones : Polyglot.Source.t -> string list

type shape =
  | Atom of string
  | Choices of string list
  | Address_match_list
  | Complex

type 'a row =
  { name : string
  ; body : 'a list
  ; text : string
  ; syntax : string
  ; flags : string list
  ; origin : Polyglot.Schema.origin
  }

val parse : scope -> string -> shape row list
val find : scope -> string -> shape row list -> shape row

val described
  :  origin:Polyglot.Schema.origin
  -> name:string
  -> flags:string list
  -> syntax:string
  -> shape row

val syntax : string -> string
val read : Polyglot.Source.t -> (string * shape row) list * (string * shape row) list
