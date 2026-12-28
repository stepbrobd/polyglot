(** read a prepared OpenNTPD release with a Bison report for [src/parse.y] *)
val read
  :  string
  -> (Polyglot.Schema.candidate * Polyglot.Inventory.entry list Lazy.t, string) result
