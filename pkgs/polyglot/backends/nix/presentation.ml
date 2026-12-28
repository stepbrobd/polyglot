open Polyglot.Schema

(* host choices precede the common type and path checks *)
type t =
  { path : scope -> form -> string list
  ; sequence : scope -> form -> string option
  ; positional : string list
  ; notice : string -> string option
  ; check : Polyglot.Schema.t -> unit
  }

let default =
  { path = (fun _ f -> [ f.name ])
  ; sequence = (fun _ _ -> None)
  ; positional = []
  ; notice = (fun _ -> None)
  ; check = ignore
  }
;;

let order t scope =
  let positional (f : form) = f.cardinality = Many && List.mem f.name t.positional in
  if List.exists positional scope.forms then Some "order" else None
;;
