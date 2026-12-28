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

type resolver = Bgp
type t

val make : ?resolver:resolver -> Polyglot.Schema.t -> (t, string) result
val find : t -> string -> field
val service_owner : Polyglot.Schema.t -> string -> string list option
val resolver : t -> resolver option

val controls
  :  Polyglot.Schema.t
  -> t
  -> Polyglot.Schema.scope
  -> (string * Polyglot.Json.t) list

val encode : Polyglot.Schema.t -> t -> Polyglot.Json.t
