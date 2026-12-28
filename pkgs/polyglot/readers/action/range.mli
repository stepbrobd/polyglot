(** Derive the integers that a parser action accepts and stores unchanged. *)

type integer =
  { bits : int
  ; signed : bool
  }

type context =
  { typedef : string -> integer option
  ; storage : Ast.expr -> integer list (** types that receive an assigned value *)
  ; accepts : string -> (integer * (int64 * int64) list) option
    (** parameter of a checking function and the values it accepts *)
  ; error : string (** function that rejects the configuration *)
  ; silent : string list (** functions without an effect on the configuration *)
  }

val constant : context -> Ast.expr -> (Z.t * integer) option

(** None when an effect on the operand lies outside the modeled subset. Conditions on
    other values leave the range unchanged because the host checks them in context. *)
val derive
  :  context
  -> slot:int
  -> operand:integer
  -> Ast.statement list
  -> (int64 * int64) list option
