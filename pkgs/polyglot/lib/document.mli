(** Finite occurrences in source order. The selected form and slot names
    belong to the checked schema. References retain their tag and spelling,
    with resolution left to the host. *)

type program = private
  { spec : Schema.program
  ; body : Program.t
  }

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
  | Identifier of string
  | Reference of
      { tag : string
      ; prefix : string
      ; name : string
      }
  | Block of t
  | Variant of occurrence
  | Series of
      { entries : occurrence list
      ; separator : string
      ; terminator : string
      }
  | Parameters of program
  | Locals of program
  | Commands of program
  | Omitted

val decode : Schema.t -> Json.t -> (t, string) result

(** Visit each program once, after validation of the whole document. *)
val iter_programs
  :  (string -> Json.fields -> Schema.program -> Program.t -> unit)
  -> t
  -> unit
