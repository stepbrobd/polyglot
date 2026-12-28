(** inventory the parser before checking lexical and action assumptions *)
val read : string -> (Polyglot.Inventory.t, string) result

val alternatives
  :  grammar:Polyglot.Schema.grammar
  -> Build.t
  -> Polyglot.Schema.scope list
  -> Polyglot.Inventory.entry list
