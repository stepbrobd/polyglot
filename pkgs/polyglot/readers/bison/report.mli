(** Grammar evidence from a GNU Bison XML report. *)

type associativity =
  | Left
  | Right
  | Nonassoc
  | Precedence

type symbol =
  { name : string
  ; tag : string option
  ; fixity : (int * associativity) option
  }

(** [rhs] retains Bison's quoted literals and midrule action symbols.
    [precedence] records an explicit [%prec] override. *)
type production =
  { number : int
  ; lhs : string
  ; rhs : string list
  ; precedence : string option
  }

type t =
  { version : string
  ; filename : string
  ; start : string
  ; productions : production list
  ; terminals : symbol list
  ; nonterminals : symbol list
  }

(** [read path] checks a report and recovers its start symbol from [$accept]. *)
val read : string -> (t, string) result

(** Bison names midrule actions [$@n] or [@n]. *)
val is_action : string -> bool

(** Symbols other than midrule actions, paired with their original one-based slots. *)
val syntax : production -> (int * string) list

(** Apply [keep] and discard productions with no finite yield before traversing
    from the start symbol. Return reachable rules in report order, excluding [$accept]. *)
val reachable : ?keep:(production -> bool) -> t -> production list
