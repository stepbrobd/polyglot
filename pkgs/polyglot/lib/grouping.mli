(** [group p xs] places the [p] occurrences first, preserving order and
    multiplicity within both blocks. Use a pure predicate. *)
val group : ('a -> bool) -> 'a list -> 'a list
