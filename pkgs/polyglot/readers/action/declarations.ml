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
      match Re.exec_opt directive line with
      | None ->
        (nesting, continued && continues), if certain && not continued then line else ""
      | Some m ->
        let rest = String.trim (Re.Group.get m 2) in
        let nesting =
          match Re.Group.get m 1, nesting with
          | "ifndef", _ ->
            let guard = n = Option.value ~default:n !first && nesting = [] in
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
        if !first = None then first := Some n;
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
      sections;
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
  let heading = Re.Perl.compile_pat ({|\b|} ^ name ^ {|\s*\{|}) in
  let declaration =
    Re.Perl.compile_pat
      {|^(?:(?:const|volatile|_Atomic) )*((?:struct |union |enum )\w+|unsigned(?: (?:int|short|char))?|\w+) ([^()\[\]:=]+)$|}
  in
  let read (path, text) m =
    let start = Re.Group.stop m 0 in
    let line n =
      1
      + String.fold_left
          (fun k c -> if c = '\n' then k + 1 else k)
          0
          (String.sub text 0 n)
    in
    let first = line (Re.Group.start m 0) in
    let rec scan n depth from found buffer =
      if n >= String.length text
      then Source.fail "unterminated %s in %s" name path
      else (
        let next = scan (n + 1) in
        match text.[n], depth with
        | '}', 0 -> List.rev found
        | '{', _ -> next (depth + 1) from found buffer
        | '}', _ ->
          Buffer.add_char buffer ' ';
          next (depth - 1) from found buffer
        | _, depth when depth > 0 -> next depth from found buffer
        | ';', _ ->
          let text =
            Buffer.contents buffer
            |> Re.replace_string (Re.compile (Re.char '*')) ~by:" * "
            |> words
          in
          let origin = Schema.origin path first ~last:(line n) in
          let entries =
            match Re.exec_opt declaration text with
            | None -> []
            | Some m ->
              let kind = Re.Group.get m 1 in
              String.split_on_char ',' (Re.Group.get m 2)
              |> List.map (fun name ->
                let name = String.trim name in
                match String.split_first ~sep:"*" name with
                | Some ("", name) -> String.trim name, { kind = kind ^ " *"; origin }
                | _ -> name, { kind; origin })
          in
          next 0 (n + 1) (List.rev_append entries found) (Buffer.create 64)
        | ('\n' | '\t' | '\r'), _ ->
          Buffer.add_char buffer ' ';
          next 0 from found buffer
        | c, _ ->
          Buffer.add_char buffer c;
          next 0 from found buffer)
    in
    scan start 0 start [] (Buffer.create 64)
  in
  match Hashtbl.find_opt t.structures name with
  | Some rows -> rows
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
      match List.filter (fun (key, _) -> key = name) (fields t structure) with
      | [ (_, { kind; origin }) ] -> Some (kind, origin :: at)
      | _ -> None)
  | _ -> None
;;

let storage t e =
  Option.bind (declared t e) (fun (kind, at) ->
    Option.map (fun (kind, extra) -> kind, at @ extra) (integer t kind))
;;
