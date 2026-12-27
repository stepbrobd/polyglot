open Polyglot

val document
  :  ?visit:(string -> Json.fields -> Schema.program -> Program.t -> unit)
  -> Schema.t
  -> Json.t
  -> (string, string) result
