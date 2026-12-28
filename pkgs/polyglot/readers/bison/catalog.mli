open Polyglot

type t =
  { start : string
  ; origin : Grammar.rule -> Schema.origin
  ; normalize : string -> string
  }

val evidence
  :  t
  -> Report.t
  -> Grammar.t
  -> (Grammar.rule * bool) list
  -> Inventory.entry list

(** Match each original occurrence to its constructor and independently report
    the citations on other forms. *)
val alternatives
  :  t
  -> constructor:string
  -> outside:(Grammar.alternative -> string option)
  -> ?envelope:(Grammar.alternative -> bool)
  -> grammar:Schema.grammar
  -> (Grammar.rule * bool) list
  -> Schema.scope list
  -> Inventory.entry list
