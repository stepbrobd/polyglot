open Polyglot

type codec =
  | Boolean
  | Uint32
  | Quoted
  | String
  | Aml
  | Map
  | Named_map
  | Prefix_map
  | Tuple of (string * codec) list
  | List of codec
  | Enum of string list
  | Other of string * string

type descriptor =
  { flags : string list
  ; codec : codec
  }

val unavailable : descriptor -> string option

type configured =
  { version : string
  ; scopes : Export.scope list
  ; rows : Export.scope -> (Export.shape Export.row * descriptor) list
  ; headers : (string * Export.shape Export.row) list
  ; registrations : ((string * string) * descriptor * Inventory.entry) list Lazy.t
  ; unexported : (string * string * string) list
  }

val configured : Source.t -> Json.t -> configured
val read : ?configured:Json.t -> string -> (Inventory.t, string) result
