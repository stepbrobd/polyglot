(** The local layout determines Nix lowering. Paths through enclosing
    blocks are derived separately for documentation and coverage. *)
type field =
  { path : string list
  ; inline : string option
  ; sequence : string option
  ; notice : string option
  ; paths : string list list
  }

type t

val make : Polyglot.Schema.t -> (t, string) result
val find : t -> string -> field

(** The option path of the NixOS module that hosts this schema, if there is one *)
val service : Polyglot.Schema.t -> string list option

val controls
  :  Polyglot.Schema.t
  -> Polyglot.Schema.scope
  -> (string * Polyglot.Json.t) list

val encode : Polyglot.Schema.t -> t -> Polyglot.Json.t
