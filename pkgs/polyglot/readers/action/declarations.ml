open Polyglot

type macro =
  { body : string
  ; origin : Schema.origin
  ; certain : bool
  }

type field =
  { kind : string
  ; origin : Schema.origin
  }

type t =
  { sections : (string * string) list
  ; macros : (string, macro) Hashtbl.t
  ; typedefs : (string, string * Schema.origin) Hashtbl.t
  ; variables : (string, string * Schema.origin) Hashtbl.t
  ; structures : (string, (string * field) list) Hashtbl.t
  }

let words s =
  Re.split (Re.Perl.compile_pat {|[\s]+|}) s
  |> List.filter (( <> ) "")
  |> String.concat " "
;;

let directive =
  Re.Perl.compile_pat
    {|^\s*#\s*(ifndef|ifdef|if|elif|else|endif|define|undef|include)\b\s*(.*)$|}
;;

let definition = Re.Perl.compile_pat {|^(\w+)([\s(]?.*)$|}

(* blank every braced body and keep its lines. %{ and %} only delimit a prologue *)
let outer =
  let delimiter = Re.Perl.compile_pat {|%[{}]|} in
  let body = Re.Perl.compile_pat {|\{[^{}]*\}|} in
  let blank m = String.map (fun c -> if c = '\n' then c else ' ') (Re.Group.get m 0) in
  let rec outer text =
    if Re.execp body text then outer (Re.replace body ~f:blank text) else text
  in
  fun text -> outer (Re.replace_string delimiter ~by:"  " text)
;;

let read ~undefined ~load roots =
  let macros = Hashtbl.create 1024 in
  let visited = Hashtbl.create 128 in
  let sections = ref [] in
  let rec visit (path, text) =
    let lines =
      Polyglot_c.active ~keep_literals:true ~path text |> String.split_on_char '\n'
    in
    let first = ref None in
    (* keep code that every configuration compiles, with its line numbers *)
    let scan (nesting, continued) (n, line) =
      let certain = List.for_all Fun.id nesting in
      let continues = String.ends_with ~suffix:"\\" line in
      if !first = None && String.trim line <> "" then first := Some n;
      match Re.exec_opt directive line with
      | None ->
        (nesting, continued && continues), if certain && not continued then line else ""
      | Some m ->
        let rest = String.trim (Re.Group.get m 2) in
        let nesting =
          match Re.Group.get m 1, nesting with
          | "ifndef", _ ->
            let guard = !first = Some n in
            (guard || List.mem rest undefined) :: nesting
          | ("if" | "ifdef"), _ -> false :: nesting
          | ("else" | "elif"), _ :: outer -> false :: outer
          | "endif", _ :: outer -> outer
          | ("else" | "elif" | "endif"), [] ->
            Source.fail "unmatched conditional at %s:%d" path n
          | (("define" | "undef") as kind), _ ->
            (match Re.exec_opt definition rest with
             | Some m when not (String.starts_with ~prefix:"(" (Re.Group.get m 2)) ->
               Hashtbl.add
                 macros
                 (Re.Group.get m 1)
                 { body = String.trim (Re.Group.get m 2)
                 ; origin = Schema.origin path n
                 ; certain = certain && kind = "define" && not continues
                 }
             | _ -> ());
            nesting
          | _ ->
            let quoted = Re.Perl.compile_pat {|^"([^"]+)"|} in
            let target =
              match Re.exec_opt quoted rest with
              | Some m -> Some (Re.Group.get m 1)
              | None ->
                Option.bind (Hashtbl.find_opt macros rest) (fun m ->
                  Option.map (fun m -> Re.Group.get m 1) (Re.exec_opt quoted m.body))
            in
            Option.iter follow target;
            nesting
        in
        (nesting, continues), ""
    in
    let _, kept =
      List.mapi (fun i line -> i + 1, line) lines |> List.fold_left_map scan ([], false)
    in
    sections := (path, String.concat "\n" kept) :: !sections
  and follow path =
    if not (Hashtbl.mem visited path)
    then (
      Hashtbl.add visited path ();
      Option.iter (fun text -> visit (path, text)) (load path))
  in
  List.iter visit roots;
  let sections = List.rev !sections in
  let globals = List.map (fun (path, text) -> path, outer text) sections in
  let table pattern add =
    let pattern = Re.Perl.compile_pat pattern in
    let rows = Hashtbl.create 256 in
    List.iter
      (fun (path, text) ->
         String.split_on_char '\n' text
         |> List.iteri (fun i line ->
           Option.iter
             (fun m -> add rows (Re.Group.get m) (Schema.origin path (i + 1)))
             (Re.exec_opt pattern (String.trim line))))
      globals;
    rows
  in
  let typedefs =
    table {|^typedef\s+(\w[\w\s]*?)\s+(\w+)\s*;|} (fun rows m origin ->
      Hashtbl.add rows (m 2) (words (m 1), origin))
  in
  let variables =
    table
      {|^(?:static\s+|extern\s+)?(?:_Thread_local\s+)?(struct\s+\w+)\s*(\*[^;()\[\]=]+);|}
      (fun rows m origin ->
         String.split_on_char ',' (m 2)
         |> List.iter (fun name ->
           match
             Re.exec_opt (Re.Perl.compile_pat {|^\*\s*(\w+)$|}) (String.trim name)
           with
           | Some g -> Hashtbl.add rows (Re.Group.get g 1) (words (m 1), origin)
           | None -> ()))
  in
  { sections; macros; typedefs; variables; structures = Hashtbl.create 32 }
;;

(* conflicting or conditional declarations have no single meaning *)
let macro t name =
  match Hashtbl.find_all t.macros name with
  | [ { body; origin; certain = true } ] -> Some (body, origin)
  | _ -> None
;;

let single table name =
  match Hashtbl.find_all table name with
  | (kind, origin) :: rest when List.for_all (fun (k, _) -> k = kind) rest ->
    Some (kind, origin)
  | _ -> None
;;

let builtin name =
  let unsigned bits = Some Range.{ bits; signed = false } in
  let signed bits = Some Range.{ bits; signed = true } in
  match name with
  | "int" | "signed int" | "int32_t" -> signed 32
  | "unsigned int" | "unsigned" | "uint32_t" -> unsigned 32
  | "int8_t" | "signed char" -> signed 8
  | "uint8_t" | "unsigned char" -> unsigned 8
  | "int16_t" | "short" -> signed 16
  | "uint16_t" | "unsigned short" -> unsigned 16
  | "int64_t" -> signed 64
  | "uint64_t" -> unsigned 64
  | _ -> None
;;

let rec integer t name =
  match builtin name with
  (* a macro can give the name another meaning *)
  | _ when Hashtbl.mem t.macros name -> None
  | Some kind -> Some (kind, [])
  | None ->
    Option.bind (single t.typedefs name) (fun (next, origin) ->
      Option.map (fun (kind, at) -> kind, origin :: at) (integer t next))
;;

let is_type t name =
  Hashtbl.mem t.typedefs name
  || List.mem
       name
       [ "int"; "unsigned"; "signed"; "char"; "short"; "long"; "void"; "const" ]
  || Option.is_some (builtin name)
;;

(* nested bodies leave their outer declaration, which still names the type *)
let fields t name =
  let tag = Re.execp (Re.Perl.compile_pat {|^(struct |union |%union$)|}) in
  let heading = Re.Perl.compile_pat ({|(?:^|\s)|} ^ name ^ {|\s*\{|}) in
  let declaration =
    Re.Perl.compile_pat
      {|^(?:(?:const|volatile|_Atomic) )*((?:struct |union |enum )\w+|unsigned(?: (?:int|short|char))?|\w+) ([^()\[\]=]+)$|}
  in
  let lines s = List.length (String.split_on_char '\n' s) - 1 in
  let entry kind origin name =
    (* the width of a bit-field is not an integer type *)
    let name, kind =
      match String.split_first ~sep:":" name with
      | Some (name, _) -> String.trim name, kind ^ " bits"
      | None -> String.trim name, kind
    in
    match String.split_first ~sep:"*" name with
    | Some ("", name) -> String.trim name, { kind = kind ^ " *"; origin }
    | _ -> name, { kind; origin }
  in
  let read (path, text) m =
    let start = Re.Group.stop m 0 in
    let first = 1 + lines (String.sub text 0 start) in
    let rest = String.sub text start (String.length text - start) in
    let stop = Polyglot_c.(code (Braces 0)) (Lexing.from_string rest) in
    let member line text =
      let last = line + lines text in
      let text = words (Re.replace_string (Re.compile (Re.char '*')) ~by:" * " text) in
      ( last
      , Option.fold
          ~none:[]
          ~some:(fun m ->
            String.split_on_char ',' (Re.Group.get m 2)
            |> List.map (entry (Re.Group.get m 1) (Schema.origin path first ~last)))
          (Re.exec_opt declaration text) )
    in
    outer (String.sub rest 0 stop)
    |> String.split_on_char ';'
    |> List.fold_left_map member first
    |> snd
    |> List.concat
  in
  match Hashtbl.find_opt t.structures name with
  | Some rows -> rows
  | None when not (tag name) -> []
  | None ->
    let rows =
      match
        List.concat_map
          (fun (path, text) -> List.map (fun m -> (path, text), m) (Re.all heading text))
          t.sections
      with
      | [ (section, m) ] -> read section m
      | _ -> []
    in
    Hashtbl.add t.structures name rows;
    rows
;;

(* the declared type of an lvalue rooted at a cast or a global pointer *)
let rec declared t : Ast.expr -> (string * Schema.origin list) option = function
  | Name name -> Option.map (fun (kind, at) -> kind, [ at ]) (single t.variables name)
  | Cast (kind, _) -> Some (kind, [])
  | Member (e, name) ->
    Option.bind (declared t e) (fun (kind, at) ->
      let structure =
        match String.split_first ~sep:" *" kind with
        | Some (kind, "") -> kind
        | _ -> kind
      in
      let structure =
        Option.fold ~none:structure ~some:fst (single t.typedefs structure)
      in
      match List.filter (fun (key, _) -> key = name) (fields t structure) with
      | [ (_, { kind; origin }) ] -> Some (kind, origin :: at)
      | _ -> None)
  | _ -> None
;;

(* a function of one parameter defined beside the grammar *)
let checker t name =
  let heading =
    Re.Perl.compile_pat ({|\b|} ^ name ^ {|\((\w[\w ]*) (\w+)\)\s*(\{[^{}]*\})|})
  in
  let found (path, text) =
    Re.all heading text
    |> List.map (fun m ->
      let line = String.split_on_char '\n' (String.sub text 0 (Re.Group.start m 0)) in
      Re.Group.(get m 1, get m 2, get m 3), [ Schema.origin path (List.length line) ])
  in
  match List.concat_map found t.sections with
  | [ definition ] -> Some definition
  | _ -> None
;;

let storage t e =
  Option.bind (declared t e) (fun (kind, at) ->
    Option.map (fun (kind, extra) -> kind, at @ extra) (integer t kind))
;;
