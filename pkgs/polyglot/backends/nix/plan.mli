(** The local layout determines Nix lowering. Paths through enclosing
    blocks are derived separately for documentation and coverage. *)
type field =
  { path : string list
  ; inline : string option
  ; sequence : string option
  ; delegated : string list option
  ; notice : string option
  ; paths : string list list
  ; service_paths : string list list
  }

type t

val make : Polyglot.Schema.t -> (t, string) result
val find : t -> string -> field
val service_owner : Polyglot.Schema.t -> string -> string list option

val controls
  :  Polyglot.Schema.t
  -> Polyglot.Schema.scope
  -> (string * Polyglot.Json.t) list

val encode : Polyglot.Schema.t -> t -> Polyglot.Json.t
