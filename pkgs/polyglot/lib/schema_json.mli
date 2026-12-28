val encode : Schema.t -> Json.t
val decode : Json.t -> (Schema.t, string) result

module Encode : sig
  val origin : Schema.origin -> Json.t
  val source : Schema.candidate -> Json.t
  val host : Schema.candidate -> Json.t
  val program_fields : Schema.program option -> Json.fields
  val form : Schema.form -> Json.fields
  val exclusion : Schema.exclusion -> Json.t
end

module Decode : sig
  val source : Json.t -> string option * (string * string) list
  val origin : Json.t -> Schema.origin
end
