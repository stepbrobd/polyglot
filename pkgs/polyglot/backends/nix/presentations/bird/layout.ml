open Polyglot
open Schema

let path scope (form : form) =
  match scope.id, String.split_on_char '-' form.name with
  | "root", "global" :: (("debug" | "watchdog") as group) :: (_ :: _ as parts) ->
    [ group; String.concat "-" parts ]
  | "root", "global" :: (_ :: _ as parts) -> [ String.concat "-" parts ]
  | "root", (("protocol" | "template" | "anonymous" | "syntax") :: _ :: _ as parts) ->
    parts
  | "root", "table" :: (_ :: _ as family) -> [ "table"; String.concat "-" family ]
  | ("static" | "bgp.channel"), [ "igp"; "table"; family ] -> [ "igp-table"; family ]
  | "bgp", [ "local"; (("as" | "address" | "port") as what) ] -> [ "local"; what ]
  | _ -> [ form.name ]
;;

let notice = function
  | "bgp.password" ->
    Some
      "Set symbol to name a constant from an included file. A literal value enters the \
       Nix store and can appear in build logs."
  | _ -> None
;;

let sequence scope (form : form) =
  match scope.id, form.cardinality, form.assigns with
  | ("bgp" | "root"), Many, Some _ -> Some "updates"
  | _ -> None
;;

let layout : Presentation.t =
  { path; notice; sequence; positional = [ "include"; "statements" ] }
;;
