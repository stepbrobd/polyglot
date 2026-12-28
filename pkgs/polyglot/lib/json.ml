type t = Yojson.Safe.t
type fields = (string * t) list

let mismatch at expected value =
  Source.fail "%s expected %s, got %s" at expected (Yojson.Safe.to_string value)
;;

let string at = function
  | `String s when String.is_valid_utf_8 s && not (String.contains s '\000') -> s
  | value -> mismatch at "UTF-8 text without NUL" value
;;

let int at = function
  | `Int n -> n
  | value -> mismatch at "an integer" value
;;

let bool at = function
  | `Bool b -> b
  | value -> mismatch at "a boolean" value
;;

let int64 at = function
  | `Int n -> Int64.of_int n
  | `Intlit s as value ->
    (match Int64.of_string_opt s with
     | Some n when Int64.to_string n = s -> n
     | _ -> mismatch at "a signed 64-bit integer" value)
  | value -> mismatch at "a signed 64-bit integer" value
;;

let list at = function
  | `List items -> items
  | value -> mismatch at "a list" value
;;

let fields at = function
  | `Assoc fields ->
    let names = Hashtbl.create (List.length fields) in
    List.iter
      (fun (name, _) ->
         if Hashtbl.mem names name then Source.fail "%s has duplicate field %S" at name;
         Hashtbl.add names name ())
      fields;
    fields
  | value -> mismatch at "an object" value
;;

let get at fields key =
  match List.assoc_opt key fields with
  | Some value -> value
  | None -> Source.fail "%s is missing field %S" at key
;;

let exact at names fields =
  List.iter
    (fun (name, _) ->
       if not (List.mem name names) then Source.fail "%s has unknown field %S" at name)
    fields;
  List.iter (fun name -> ignore (get at fields name)) names
;;

let record ?(defaults = []) at names obj =
  let actual = fields at obj in
  let missing (key, _) =
    match List.assoc_opt key actual with
    | None -> true
    | Some `Null -> Source.fail "%s must omit %S instead of supplying null" at key
    | Some _ -> false
  in
  let fields = actual @ List.filter missing defaults in
  exact at names fields;
  get at fields
;;

let read path = Source.protect (fun () -> Yojson.Safe.from_file path)
let encode value = Yojson.Safe.pretty_to_string value ^ "\n"
