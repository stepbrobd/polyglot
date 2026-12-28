open Polyglot
open Schema
open Printf

let join sep f xs = String.concat sep (List.map f xs)

let words =
  String.split_on_char
    ' '
    "and as assert asr begin class constraint do done downto effect else end exception \
     external false for fun function functor if in include inherit initializer land lazy \
     let lor lsl lsr lxor match method mod module mutable new nonrec object of open or \
     private rec sig struct then to true try type val virtual when while with"
;;

let stem s =
  let s =
    String.map
      (function
        | '-' | '.' -> '_'
        | c -> c)
      s
    |> String.lowercase_ascii
  in
  match s with
  | "*" -> "star"
  | _ when s.[0] < 'a' || s.[0] > 'z' -> "n_" ^ s
  | _ -> s
;;

let name s =
  let base = stem s in
  if List.mem base words then base ^ "_" else base
;;

let distinct ?(encode = name) where names =
  if
    List.length names
    <> List.length (List.sort_uniq String.compare (List.map encode names))
  then Source.fail "OCaml name collision in %s" where
;;

let cap s = String.capitalize_ascii (stem s)
let ty id = "s_" ^ stem id

let choice ?extra tokens =
  distinct
    ~encode:cap
    "choices"
    (tokens @ Option.to_list (Option.map (fun (t, _, _) -> t) extra));
  let tags = List.map (fun s -> "`" ^ cap s, sprintf "`String %S" s) tokens in
  let cases = List.map (fun (t, v) -> t, t ^ " -> " ^ v) tags in
  let cases =
    match extra with
    | None -> cases
    | Some (t, typ, code) ->
      let tag = "`" ^ cap t in
      (tag ^ " of " ^ typ, tag ^ " x -> " ^ code) :: cases
  in
  "[ " ^ join " | " fst cases ^ " ]", "(function " ^ join " | " snd cases ^ ")"
;;

let rec codec program = function
  | Boolean _ -> "bool", "(fun x -> `Bool x)"
  | Integer _ -> "int64", "Builder.integer"
  | Integer_expr _ ->
    ( "[ `Number of int64 | `Symbol of string ]"
    , "(function `Number n -> Builder.integer n | `Symbol x -> `Assoc [\"symbol\", \
       `String x])" )
  | Enum tokens -> choice tokens
  | Named_choice { tokens; tag; _ } ->
    choice ~extra:(tag, "string", sprintf "`Assoc [%S, `String x]" tag) tokens
  | Or_token { tokens; item } ->
    let t, f = codec program item in
    let f =
      match item with
      | Ip _ | Lexeme _ -> sprintf "Builder.scalar [%s]" (join "; " (sprintf "%S") tokens)
      | _ -> f
    in
    choice ~extra:("value", t, f ^ " x") tokens
  | Variant id -> ty id, "Builder.encode"
  | Series { scope; _ } | Block scope -> ty scope ^ " list", "Builder.block"
  | Word | Lexeme _ | Quoted _ | Identifier | Symbol _ | Ip _ | Escaped _ | Braced ->
    "string", "(fun x -> `String x)"
  | Syntax _ -> "Builder.tree", "Builder.tree"
  | Parameters | Locals ->
    "string list", sprintf "Builder.bindings %S" (Option.get program).scalar
  | Commands finish ->
    let t, f =
      match finish with
      | Return -> "Builder.expr", "(fun x -> `Assoc [\"return\", Builder.expr x])"
      | Decision -> choice (List.map fst (Option.get program).exits)
    in
    ( sprintf "[ `Assign of Builder.place * Builder.expr | `Exit of %s ] list" t
    , "Builder.commands " ^ f )
  | Optional_arg _ -> Source.fail "Nested optional field"
;;

let generate schema =
  let { program; root; scopes; _ } = data schema in
  distinct
    ~encode:cap
    "scope names"
    ([ "Builder"; "Option"; "Fun"; "Polyglot" ] @ List.map (fun s -> s.id) scopes);
  let signature, implementation = Buffer.create 4096, Buffer.create 4096 in
  let intf fmt = bprintf signature fmt
  and impl fmt = bprintf implementation fmt in
  (* sealing the aliases prevents mixing scopes and profiles *)
  let declare scope =
    intf "type %s\n" (ty scope.id);
    impl "type %s = Builder.item\n" (ty scope.id)
  in
  let constructor scope (form : form) =
    let id = form_id scope form in
    distinct id (List.map fst form.args);
    let slot i (key, kind) =
      let var = "p" ^ string_of_int i in
      match kind with
      | Optional_arg { item; _ } | ((Parameters | Locals) as item) ->
        let t, f = codec program item in
        let label = "?" ^ name key ^ ":" in
        ( true
        , label ^ t
        , label ^ var
        , sprintf "Option.map (fun x -> %S, %s x) %s" key f var )
      | _ ->
        let t, f = codec program kind in
        false, t, var, sprintf "Some (%S, %s %s)" key f var
    in
    let fields = List.mapi slot form.args in
    (* optional labels need a final positional argument for erasure *)
    let optional, required = List.partition (fun (o, _, _, _) -> o) fields in
    let args = optional @ required in
    let args =
      if optional <> [] && required = [] then args @ [ false, "unit", "()", "" ] else args
    in
    let fname = name form.name in
    intf
      "val %s : %s%s\n"
      fname
      (join "" (fun (_, t, _, _) -> t ^ " -> ") args)
      (ty scope.id);
    impl
      "let %s %s () = Builder.item %S [%s]\n"
      fname
      (join " " (fun (_, _, p, _) -> p) args)
      id
      (join "; " (fun (_, _, _, code) -> code) fields)
  in
  let scope s =
    distinct s.id (List.map (fun (f : form) -> f.name) s.forms);
    intf "module %s : sig\n" (cap s.id);
    impl "module %s = struct\n" (cap s.id);
    List.iter (constructor s) s.forms;
    intf "end\n";
    impl "end\n"
  in
  List.iter declare scopes;
  intf
    "val document : Polyglot.Schema.t -> %s list -> (Polyglot.Document.t, string) result\n"
    (ty root);
  impl "let document = Builder.document %S\n" (Builder.fingerprint schema);
  List.iter scope scopes;
  printf
    "include (struct\n%send : sig\n%send)\n"
    (Buffer.contents implementation)
    (Buffer.contents signature)
;;

let () =
  let ( let* ) = Result.bind in
  let run () =
    let* path =
      match Sys.argv with
      | [| _; path |] -> Ok path
      | _ -> Error "Expected one schema path"
    in
    let* json = Json.read path in
    let* schema = Schema_json.decode json in
    Source.protect (fun () -> generate schema)
  in
  match run () with
  | Ok () -> ()
  | Error s ->
    prerr_endline s;
    exit 1
;;
