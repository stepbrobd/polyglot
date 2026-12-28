open Polyglot

let fingerprint schema = Source.digest (Json.encode (Schema_json.encode schema))

(* defer encoding until document can report errors through its result *)
type item = unit -> Json.t

let encode (item : item) = item ()
let block items = `List (List.map encode items)

let scalar tokens s =
  if List.mem s tokens then Source.fail "%S requires its keyword constructor" s;
  `String s
;;

let document expected schema =
  if fingerprint schema <> expected
  then fun _ -> Error "Generated constructors and schema differ"
  else (
    let scope = (Schema.data schema).root in
    fun items ->
      Result.bind
        (Source.protect (fun () -> block items))
        (fun body ->
           Document.decode schema (`Assoc [ "scope", `String scope; "items", body ])))
;;

let item form args : Json.t =
  `Assoc [ "form", `String form; "args", `Assoc (List.filter_map Fun.id args) ]
;;

let integer n : Json.t = `Intlit (Int64.to_string n)

let bindings scalar names =
  `List (List.map (fun x -> `Assoc [ "name", `String x; "type", `String scalar ]) names)
;;

type tree =
  | Leaf of string
  | Branch of string * tree list

let rec tree = function
  | Leaf token -> `String token
  | Branch (tag, children) -> `Assoc [ tag, `List (List.map tree children) ]
;;

type place =
  | Local of string
  | Attribute of string

type expr =
  | Number of int64
  | Read of place
  | Binary of string * expr * expr
  | Call of string * expr list

let place = function
  | Local x -> `String x
  | Attribute x -> `Assoc [ "attribute", `String x ]
;;

let rec expr = function
  | Number n -> integer n
  | Read x -> place x
  | Binary (op, x, y) -> `Assoc [ op, `List [ expr x; expr y ] ]
  | Call (name, args) ->
    `Assoc [ "call", `Assoc [ "name", `String name; "args", `List (List.map expr args) ] ]
;;

let commands finish statements : Json.t =
  let command = function
    | `Assign (dst, x) -> `Assoc [ "assign", `List [ place dst; expr x ] ]
    | `Exit x -> finish x
  in
  `List (List.map command statements)
;;
