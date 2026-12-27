val encode : Schema.t -> Json.t
val decode : Json.t -> (Schema.t, string) result

module Encode : sig
  val build : Schema.build -> Json.t
  val program_fields : Schema.program option -> Json.fields
  val form : Schema.scope -> Schema.form -> Json.fields
  val exclusion : Schema.exclusion -> Json.t
end
