open Polyglot.Schema

(* nginx runs or tests these directives in file order *)
let sequence _ (form : form) =
  match form.assigns with
  | Some "codes" -> Some "rewrites"
  | Some "rules" -> Some "access"
  | _ -> None
;;

let layout = { Presentation.default with sequence; positional = [ "include" ] }
