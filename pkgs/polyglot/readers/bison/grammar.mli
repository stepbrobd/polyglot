(** Source rules for the supported Yacc fragment with C actions. *)

type rule =
  { lhs : string
  ; heading : Polyglot.Schema.origin * string
  ; rhs : string list
  ; precedence : string option
  ; midrules : string list
  ; action : string option
  ; origin : Polyglot.Schema.origin
  ; physical : Polyglot.Schema.origin
  ; lines : string
  }

type t =
  { prelude : string
  ; rules : rule list
  ; epilogue : string
  }

(** Single-line directives with one optional tag followed by names.
    The report records the assembled types but cannot establish source agreement. *)
val declarations : string -> string -> (string * string option) list

val initial_actions : string -> (int * string) list

(** Yacc permits an omitted epilogue. Some assemblers always emit its delimiter. *)
val read : ?require_epilogue:bool -> filename:string -> string -> t

val describe : rule -> string

(** Match one source occurrence per named production, preserving source order.
    Reachability uses [Report.reachable] with the supplied root selection.
    Equal rule shapes must agree on reachability. *)
val join
  :  ?keep:(Report.production -> bool)
  -> Report.t
  -> rule list
  -> (rule * bool) list

type alternative =
  { rule : rule
  ; active : bool
  ; tag : string
  }

(** Use the RHS and precedence as the branch key. Equal shapes retain
    their ordinal among occurrences of that shape, even if lines move. *)
val alternatives : (rule * bool) list -> alternative list

(** Normalize midrule action names and assign occurrence tags in report order. *)
val report_tags : Report.t -> (Report.production * string) list

val signature : alternative -> string
