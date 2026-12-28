(** Read a BIRD source tree after [make prepare] with a Bison XML report. *)
val read
  :  ?major:int
  -> string
  -> (Polyglot.Schema.candidate * Polyglot.Inventory.entry list Lazy.t, string) result
