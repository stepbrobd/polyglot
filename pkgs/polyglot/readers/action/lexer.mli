(** Parse a C action after expanding object-like macros. None marks an action outside
    the supported expressions and statements. *)
val parse
  :  macro:(string -> string option)
  -> is_type:(string -> bool)
  -> string
  -> Ast.statement list option
