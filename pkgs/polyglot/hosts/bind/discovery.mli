open Polyglot

type codec =
  | Boolean
  | Uint32
  | Quoted
  | String
  | Sensitive
  | Unquoted
  | Bracketed
  | Optional_bracketed
  | Aml
  | Map
  | Named_map
  | Prefix_map
  | Tuple of (string * codec) list
  | Keyed of (string * codec) list
  | Keyword of
      { optional : bool
      ; name : string
      ; item : codec
      }
  | List of string * codec
  | Enum of string list
  | Other of string * string

type descriptor =
  { flags : string list
  ; codec : codec
  ; fields : (string * string) list (** nested fields with one of their flags *)
  }

val exported_flags : string -> string list -> string list
val unavailable : descriptor -> string option

type configured =
  { version : string
  ; scopes : Export.scope list
  ; rows : Export.scope -> (Export.shape Export.row * descriptor) list
  ; headers : (string * Export.shape Export.row) list
  ; registrations : ((string * string) * descriptor * Inventory.entry) list Lazy.t
  }

(* [origin] locates a clause that the grammar files omit *)
val configured
  :  origin:(Export.scope -> string -> Schema.origin)
  -> Source.t
  -> Json.t
  -> configured

val verify : Source.t -> Json.t -> unit
val read : ?configured:Json.t -> string -> (Inventory.t, string) result
