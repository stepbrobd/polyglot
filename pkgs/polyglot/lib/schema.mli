include module type of Schema_types

type t

val identifier : ?max_length:int -> ?except:string -> unit -> kind
val address : ?family:family -> ?prefix:prefix -> ?zone:bool -> unit -> kind
val optional : ?prefix:string -> ?suffix:string -> kind -> kind

val series
  :  ?separator:string
  -> ?terminator:string
  -> ?text:bool
  -> ?min:int
  -> ?max:int
  -> ?additive:bool
  -> string
  -> kind

val origin : ?column:int -> ?last:int -> string -> int -> origin

(** Merge adjacent literals. [form] applies this to its pieces. *)
val join : piece list -> piece list

val form
  :  ?identity:string
  -> ?assigns:string
  -> ?cardinality:cardinality
  -> ?docs:doc
  -> ?review:string
  -> origins:origin list
  -> string
  -> (string * kind) list
  -> piece list
  -> form

val check_sources : string option -> (string * string) list -> unit
val check : candidate -> (t, string) result
val data : t -> candidate

(** Text that is a [whole] statement in a list can hold several statements. *)
val render_syntax : ?whole:bool -> t -> at:string -> start:string -> Json.t -> lexeme list

(** Whether native text holds complete statements, for a language with such text. *)
val lines : t -> (string -> bool) option

val scope : t -> string -> scope
val select : t -> string -> (t, string) result
val form_id : scope -> form -> string
val word : string -> bool

(** Source spelling of a logical identifier, including delimiters when necessary. *)
val spell : ?except:string -> t -> string -> string option
