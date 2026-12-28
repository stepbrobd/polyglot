(** match the release exports against the configured library *)
val read
  :  descriptors:string
  -> string
  -> (Polyglot.Schema.candidate * Polyglot.Inventory.entry list Lazy.t, string) result
