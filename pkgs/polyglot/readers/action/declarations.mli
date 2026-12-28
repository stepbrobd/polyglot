(** Resolve C declarations visible to a parser from its headers. *)

type t

(** Read the roots and every quoted include that [load] can supply. Code under a
    conditional is ignored unless it tests an include guard or an [undefined] name. *)
val read
  :  undefined:string list
  -> load:(string -> string option)
  -> (string * string) list
  -> t

(** An object-like macro with one unconditional definition. *)
val macro : t -> string -> (string * Polyglot.Schema.origin) option

val integer : t -> string -> (Range.integer * Polyglot.Schema.origin list) option
val is_type : t -> string -> bool

(** Type, parameter and body of a function with one parameter and no nested blocks. *)
val checker
  :  t
  -> string
  -> ((string * string * string) * Polyglot.Schema.origin list) option

(** The declared C type of the same expressions as [storage]. *)
val declared : t -> Ast.expr -> (string * Polyglot.Schema.origin list) option

(** The integer type of a field reached from a cast or a global pointer. *)
val storage : t -> Ast.expr -> (Range.integer * Polyglot.Schema.origin list) option
