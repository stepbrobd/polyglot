type place =
  | Local of string
  | Attribute of string

type expression = private
  | Number of int64
  | Read of place
  | Binary of string * expression * expression
  | Call of string * expression list

type command = private
  | Assign of place * expression
  | Return_value of expression
  | Exit of string

type t = private
  { parameters : string list
  ; locals : string list
  ; commands : command list
  }

(* calls are opaque, and may perform additional reads and writes *)
type access =
  | Load of place
  | Invoke of string
  | Check_nonzero of string

val defaults : (string * Schema.kind) list -> Json.fields

val parse
  :  Schema.t
  -> Schema.program
  -> string
  -> (string * Schema.kind) list
  -> (string -> Json.t)
  -> t

val accesses : Schema.program -> command -> access list
