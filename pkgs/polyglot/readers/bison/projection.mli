(** Keep each joined source occurrence unless excluded or supplied by the document. *)
val make
  :  scope:string
  -> origin:(Grammar.rule -> Polyglot.Schema.origin)
  -> outside:(Grammar.alternative -> string option)
  -> ?envelope:(Grammar.alternative -> bool)
  -> (Grammar.rule * bool) list
  -> (string -> Polyglot.Schema.token)
  -> Polyglot.Schema.grammar * Polyglot.Schema.exclusion list
