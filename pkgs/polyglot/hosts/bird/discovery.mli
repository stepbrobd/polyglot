(** Inspect prepared grammar and lexer evidence without assuming the published
    subset or requiring BGP in the configured protocol set. *)
val read : ?major:int -> string -> (Polyglot.Inventory.t, string) result

val alternatives
  :  grammar:Polyglot.Schema.grammar
  -> Build.t
  -> Polyglot.Schema.scope list
  -> Polyglot.Inventory.entry list
