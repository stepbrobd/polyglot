(** Derive the integers that a parser action accepts and stores unchanged. *)

type integer =
  { bits : int
  ; signed : bool
  }

type context =
  { typedef : string -> integer option
  ; storage : Ast.expr -> integer option (** type of an assigned field *)
  ; accepts : string -> int64 option (** upper limit enforced by a checking function *)
  ; error : string (** function that rejects the configuration *)
  }

val constant : context -> Ast.expr -> (Z.t * integer) option

(** None when an effect on the operand lies outside the modeled subset. Conditions on
    other values leave the range unchanged because the host checks them in context. *)
val derive
  :  context
  -> slot:int
  -> operand:integer
  -> universe:int64 * int64
  -> Ast.statement list
  -> (int64 * int64) list option
