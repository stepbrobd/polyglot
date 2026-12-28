type operator =
  | Add
  | Sub
  | Mul
  | Div
  | Shl
  | Lt
  | Le
  | Gt
  | Ge
  | Eq
  | Ne
  | And
  | Or

type expr =
  | Int of int64
  | Slot of int
  | Result
  | Name of string
  | Member of expr * string
  | Cast of string * expr
  | Not of expr
  | Binary of operator * expr * expr
  | Choice of expr * expr * expr
  | Call of expr * expr list
  | Assign of expr * expr
  | Other of expr list

type statement =
  | Do of expr
  | If of expr * statement list * statement list
  | Block of statement list
