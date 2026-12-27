open Polyglot

type codec =
  | Boolean
  | Uint32
  | Enum of string list
  | Other of string

type descriptor =
  { flags : string list
  ; codec : codec
  }

val configured
  :  Source.t
  -> Json.t
  -> string * (Export.scope -> (Export.shape Export.row * descriptor) list)

val read : ?configured:Json.t -> string -> (Inventory.t, string) result
