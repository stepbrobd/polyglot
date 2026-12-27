type scope =
  | Options
  | Primary_zone

val id : scope -> string
val path : scope -> string

type shape =
  | Atom of string
  | Choices of string list
  | Complex

type 'a row =
  { name : string
  ; body : 'a list
  ; text : string
  ; flags : string list
  ; origin : Polyglot.Schema.origin
  }

val named : string -> shape row list
val parse : scope -> string -> shape row list
val find : scope -> string -> shape row list -> shape row
