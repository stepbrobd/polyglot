val inventory
  :  ?cases:Polyglot.Inventory.entry list Lazy.t
  -> Polyglot_nix.Plan.t
  -> Polyglot.Schema.t
  -> Polyglot.Json.t

val options : Polyglot_nix.Plan.t -> Polyglot.Schema.t -> Polyglot.Json.t
val snapshot : Polyglot.Json.t -> (Polyglot.Inventory.t, string) result
