(** Inspect prepared grammar and lexer evidence without assuming the published
    subset or requiring BGP in the configured protocol set. *)
val read : ?major:int -> string -> (Polyglot.Inventory.t, string) result
