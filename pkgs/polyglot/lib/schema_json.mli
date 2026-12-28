val format : int
val encode : Schema.t -> Json.t
val decode : Json.t -> (Schema.t, string) result

module Encode : sig
  val origin : Schema.origin -> Json.t
  val source : Schema.candidate -> Json.t
  val host : Schema.candidate -> Json.t
  val language_fields : Schema.candidate -> Json.fields
  val grammar : Schema.grammar -> Json.t
  val terminal : Schema.token -> Json.t
  val types : Schema.signature -> (string * Json.t) list
  val form : Schema.form -> Json.fields
  val exclusion : Schema.exclusion -> Json.t
end

module Decode : sig
  val grammar : Json.t -> Schema.grammar
  val source : Json.t -> string option * (string * string) list
  val origin : Json.t -> Schema.origin
end
