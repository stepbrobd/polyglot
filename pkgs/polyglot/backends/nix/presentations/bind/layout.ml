open Polyglot
open Schema

let path scope (form : form) =
  match scope.id, String.split_first ~sep:"-" form.name with
  | ("named" | "view"), Some ("zone", kind)
    when form.identity = Some "name" || kind = "block" -> [ "zone"; kind ]
  | _ -> [ form.name ]
;;

let notice = function
  | "named.dlz.database"
  | "view.dlz.database"
  | "named.key-store.pkcs11-uri"
  | "named.key.secret"
  | "view.key.secret"
  | "options.cookie-secret" ->
    Some
      "Keep credentials out of BIND settings. Nix stores the configuration and may print \
       it in build logs."
  | _ -> None
;;

let check schema =
  if (data schema).root = "named"
  then (
    match
      List.find_opt (fun (f : form) -> f.name = "options") (scope schema "named").forms
    with
    | Some { cardinality = Optional; args = [ ("value", Block "options") ]; _ } -> ()
    | _ -> Source.fail "expected a single named.options block")
;;

let layout = { Presentation.default with path; notice; positional = [ "include" ]; check }
