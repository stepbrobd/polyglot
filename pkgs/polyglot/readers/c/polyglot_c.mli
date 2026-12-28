(** Blank comments and optionally literals, preserving offsets and line breaks. *)
val active : ?keep_literals:bool -> ?path:string -> string -> string

(** Resume after the opening delimiter and return the closing delimiter's offset. *)
type region =
  | Prologue
  | Braces of int

val code : region -> Lexing.lexbuf -> int
val comment : Lexing.lexbuf -> unit
val advance : Lexing.lexbuf -> unit
val fail : Lexing.lexbuf -> string -> 'a
