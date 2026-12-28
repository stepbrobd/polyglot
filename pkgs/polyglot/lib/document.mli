(** Finite occurrences in source order. The selected form and slot names
    belong to the checked schema. References retain their tag and spelling,
    with resolution left to the host. *)

type t = private
  { schema : Schema.t
  ; scope : Schema.scope
  ; items : occurrence list
  }

and occurrence = private
  { at : string
  ; form : Schema.form
  ; args : (string * value) list
  }

and value = private
  | Boolean of
      { value : bool
      ; yes : string
      ; no : string
      }
  | Integer of int64
  | Quoted of string
  | Token of string
  | Phrase of Schema.lexeme list
  | Identifier of string
  | Block of t
  | Variant of occurrence
  | Series of
      { entries : entry list
      ; separator : string
      ; terminator : string
      }
  | Omitted

(** Only the host parses native text. *)
and entry = private
  | Entry of occurrence
  | Native of string

val decode : Schema.t -> Json.t -> (t, string) result

(** Visit occurrences in pre-order, including choices and list entries. *)
val iter : (occurrence -> unit) -> t -> unit
