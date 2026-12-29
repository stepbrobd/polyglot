open Polyglot
open Schema

(* the constants of a block, with the scope of the statements inside *)
let contexts =
  [ "main", ("NGX_CORE_MODULE", "NGX_MAIN_CONF"), "main"
  ; "events", ("NGX_EVENT_MODULE", "NGX_EVENT_CONF"), "events"
  ; "http", ("NGX_HTTP_MODULE", "NGX_HTTP_MAIN_CONF"), "http"
  ; "http.server", ("NGX_HTTP_MODULE", "NGX_HTTP_SRV_CONF"), "server"
  ; "http.server.if", ("NGX_HTTP_MODULE", "NGX_HTTP_SIF_CONF"), "server"
  ; "http.location", ("NGX_HTTP_MODULE", "NGX_HTTP_LOC_CONF"), "location"
  ; "http.location.if", ("NGX_HTTP_MODULE", "NGX_HTTP_LIF_CONF"), "if in location"
  ; "http.location.limit_except", ("NGX_HTTP_MODULE", "NGX_HTTP_LMT_CONF"), "limit_except"
  ; "http.upstream", ("NGX_HTTP_MODULE", "NGX_HTTP_UPS_CONF"), "upstream"
  ; "stream", ("NGX_STREAM_MODULE", "NGX_STREAM_MAIN_CONF"), "stream"
  ; "stream.server", ("NGX_STREAM_MODULE", "NGX_STREAM_SRV_CONF"), "server"
  ; "stream.upstream", ("NGX_STREAM_MODULE", "NGX_STREAM_UPS_CONF"), "upstream"
  ; "mail", ("NGX_MAIL_MODULE", "NGX_MAIL_MAIN_CONF"), "mail"
  ; "mail.server", ("NGX_MAIL_MODULE", "NGX_MAIL_SRV_CONF"), "server"
  ]
;;

(* characters that need no quotes. A number sign can only start a comment at the start *)
let bare = "[]!$-&(-:<-Z^-z|~[][]!#-&(-:<-Z^-z|~[]*"

(* A word of the file as the host reads it. It ends before a space, a semicolon or an opening
   brace that does not follow a dollar sign. Only a quote at its start encloses it *)
let quoted = {|"([^"\\]|\\.)*"|'([^'\\]|\\.)*'|}

let word =
  let special = "|\\\\.|[$][{]*" in
  let blank = " \t\r\n" in
  Printf.sprintf {|([^%s;{}"'#$\\]%s)([^%s;{$\\]%s)*|} blank special blank special
;;

(* A parenthesis after a string starts another word. The parser of Lua blocks does not read
   words *)
let text =
  { string = Printf.sprintf "(%s)[)]*" quoted
  ; comment = "#[^\n]*"
  ; stop = "_by_lua_block"
  ; word = Some word
  ; terminator = Some ";"
  }
;;

let argument = Text bare
let row = "statement"
let statements ?additive () = series ~separator:"\n" ~text:true ?additive row

let words ?additive ?most least =
  series ~separator:" " ~min:least ?max:most ?additive "argument"
;;

(* a number with one of these units or none *)
let size units = Printf.sprintf "(%s)?" (String.concat "|" (List.map fst units))

(* the units appear in descending order and a last number without one counts seconds *)
let time units =
  let number = "[0-9]+" in
  let optional units =
    String.concat "" (List.map (fun u -> Printf.sprintf "(%s%s)?" number u) units)
  in
  let rec ending before = function
    | [] -> []
    | u :: rest -> (optional before ^ number ^ u) :: ending (before @ [ u ]) rest
  in
  let descending (_, a) (_, b) = Int64.compare b a in
  let units = List.map fst (List.sort descending units) in
  String.concat "|" ((optional units ^ number) :: ending [] units)
;;

let choice tokens =
  match List.partition (fun t -> t = "on" || t = "off") tokens with
  | [ _; _ ], [] -> Boolean { yes = "on"; no = "off" }
  | [ _; _ ], tokens -> Or_token { item = Boolean { yes = "on"; no = "off" }; tokens }
  | _ -> Enum tokens
;;

(* the scope that names the words of a set *)
let mask (d : Discovery.directive) = d.owner ^ "." ^ d.name

(* the shape of a directive that ends with a semicolon *)
let simple units (d : Discovery.directive) =
  let units key = List.assoc key units in
  (* one list stands for several directives that add up *)
  let additive = Setter.uniform d.setter && not d.once in
  let card = if d.once || additive then Optional else Many in
  let value kind =
    ( card
    , None
    , [ "value", kind ]
    , [ Literal (d.name ^ " "); Argument "value"; Literal ";" ] )
  in
  match d.slot with
  | Flag -> value (choice [ "on"; "off" ])
  | Number (low, high) -> value (Integer [ low, high ])
  | Size -> value (Lexeme ("[0-9]+" ^ size (units "size")))
  | Offset -> value (Lexeme ("[0-9]+" ^ size (units "off")))
  | Milliseconds -> value (Lexeme (time (units "msec")))
  | Seconds -> value (Lexeme (time (units "sec")))
  | Text | Texts -> value argument
  | Choice tokens -> value (choice tokens)
  | Mask _ -> value (series ~separator:" " ~min:d.least ?max:d.most ~additive (mask d))
  | Pair ->
    ( Many
    , Some "key"
    , [ "key", argument; "value", argument ]
    , [ Literal (d.name ^ " ")
      ; Argument "key"
      ; Literal " "
      ; Argument "value"
      ; Literal ";"
      ] )
  | Custom when d.setter.name = "ngx_conf_set_bufs_slot" ->
    ( card
    , None
    , [ "number", Integer [ 1L, Int64.max_int ]
      ; "size", Lexeme ("0*[1-9][0-9]*" ^ size (units "size"))
      ]
    , [ Literal (d.name ^ " ")
      ; Argument "number"
      ; Literal " "
      ; Argument "size"
      ; Literal ";"
      ] )
  | Custom ->
    (match d.least, d.most with
     (* a second one has no effect *)
     | 0, Some 0 -> Optional, None, [], [ Literal (d.name ^ ";") ]
     | 0, Some 1 ->
       ( Optional
       , None
       , [ "value", optional ~prefix:" " argument ]
       , [ Literal d.name; Argument "value"; Literal ";" ] )
     | 1, Some 1 -> value argument
     | least, most -> value (words ~additive ?most least))
;;

type block =
  | Rows
  | Scope of string

let assigned key =
  let set = Re.Perl.compile_pat ("cf->" ^ key ^ " = ([A-Z_]+);") in
  fun (f : Setter.t) -> Re.all set f.body |> List.map (fun m -> Re.Group.get m 1)
;;

let commands = assigned "cmd_type"
let modules = assigned "module_type"

(* the setter of a block selects the statements that can follow *)
let inside parent (d : Discovery.directive) =
  let _, (kind, _), _ = List.find (fun (id, _, _) -> id = parent) contexts in
  let kind = Option.value ~default:kind (List.nth_opt (modules d.setter) 0) in
  let entered =
    List.filter
      (fun (_, (m, command), _) -> m = kind && List.mem command (commands d.setter))
      contexts
  in
  let nested (id, _, _) = id = parent || String.starts_with ~prefix:(parent ^ ".") id in
  match entered, List.filter nested entered with
  | [], _ when Setter.includes "cf->handler = " d.setter -> Rows
  | [ (id, _, _) ], _ | _, [ (id, _, _) ] -> Scope id
  | _ -> Source.fail "Unknown nginx block %s in %s" d.name parent
;;

let braces head name = head @ [ Literal " {\n"; Argument name; Literal "\n}" ]

let nested (d : Discovery.directive) block =
  let kind =
    match block with
    | Rows -> statements ~additive:(d.least = 0) ()
    | Scope id -> Block id
  in
  let open_ head name = braces (Literal d.name :: head) name in
  let card = if d.once then Optional else Many in
  match d.name, block, d.least, d.most with
  (* the rows of several blocks without arguments add up *)
  | _, Rows, 0, Some 0 -> Optional, None, [ "value", kind ], open_ [] "value", None
  | _, Rows, least, most ->
    ( Many
    , None
    , [ "args", words ?most least; "rows", kind ]
    , open_ [ Literal " "; Argument "args" ] "rows"
    , None )
  | _, Scope _, 0, Some 0 when d.once ->
    Optional, None, [ "value", kind ], open_ [] "value", None
  | _, Scope _, 0, Some 0 ->
    ( Many
    , Some "label"
    , [ "label", Lexeme "[ -~]+"; "value", kind ]
    , braces [ Literal "# "; Argument "label"; Literal ("\n" ^ d.name) ] "value"
    , Some
        "The host has no name for this block. The label goes into a comment. The first \
         server of an address is its default unless another one has `default_server`." )
  | "location", _, _, _ ->
    ( Many
    , Some "match"
    , [ "match", Lexeme (Printf.sprintf {|((=|~|~[*]|\^~)[ ]+)?(%s|%s)|} quoted word)
      ; "value", kind
      ]
    , open_ [ Literal " "; Argument "match" ] "value"
    , Some
        "The key is the text before the brace, such as `/static/`, `= /exact` or `~ \
         \\.php$`, in quotes where nginx needs them. nginx tries regular expressions in \
         file order." )
  | _, Scope _, 1, Some 1 ->
    ( card
    , Some "name"
    , [ "name", argument; "value", kind ]
    , open_ [ Literal " "; Argument "name" ] "value"
    , None )
  | "if", Scope _, least, most ->
    ( card
    , None
    , [ "condition", words ?most least; "body", kind ]
    , open_ [ Literal " ( "; Argument "condition"; Literal " )" ] "body"
    , Some "The words between the parentheses, such as `$request_method`, `=` and `POST`."
    )
  | _, Scope _, least, most ->
    ( card
    , None
    , [ "args", words ?most least; "body", kind ]
    , open_ [ Literal " "; Argument "args" ] "body"
    , None )
;;

(* directives whose order matters append to one array, and others write one field *)
let destination peers (d : Discovery.directive) =
  let push = Re.Perl.compile_pat {|ngx_array_push\([a-z]+->rules\)|} in
  if Setter.includes "lcf->codes" d.setter
  then Some "codes"
  else if Re.execp push d.setter.body
  then Some "rules"
  else (
    let shares (p : Discovery.directive) =
      p.once && d.once && p.owner = d.owner && p.field = d.field
    in
    match List.filter shares peers with
    | first :: _ :: _ -> Some first.name
    | _ -> None)
;;

let ordered = [ "codes"; "rules" ]
let includes (d : Discovery.directive) = d.setter.name = "ngx_conf_include"

(* a switch of the build enables a module or its whole family *)
let switch options =
  let pattern = Re.Perl.compile_pat {|(--with-[a-z0-9_]+)\)|} in
  let known = Re.all pattern options |> List.map (fun m -> Re.Group.get m 1) in
  let filter = Re.compile (Re.str "_filter_") in
  fun owner ->
    let parts name = List.tl (String.split_on_char '_' name) in
    let family = List.take 1 (parts owner) in
    [ parts owner; parts (Re.replace_string filter ~by:"_" owner); family ]
    |> List.map (fun name -> "--with-" ^ String.concat "_" name)
    |> List.find_opt (fun option -> List.mem option known)
;;

let hint units (d : Discovery.directive) =
  let sizes key =
    let names = List.map (fun (unit, _) -> "`" ^ unit ^ "`") (List.assoc key units) in
    Some ("A number of bytes, or of one of the units " ^ String.concat ", " names ^ ".")
  in
  match d.slot with
  | Size -> sizes "size"
  | Offset -> sizes "off"
  | Milliseconds ->
    Some "A time such as `1m30s` or `500ms`. A plain number counts seconds."
  | Seconds -> Some "A time such as `1h30m`. A plain number counts seconds."
  | Pair -> Some "nginx also accepts a name several times. Use `statements` for that."
  | Custom when includes d ->
    Some
      "nginx reads the files at this place, after the other directives of the block that \
       have no block themselves."
  | _ -> None
;;

let read dir =
  Source.protect (fun () ->
    let t = Discovery.discover dir in
    if not (Re.execp (Re.Perl.compile_pat {|^1\.[0-9]+\.[0-9]+$|}) t.version)
    then Source.fail "Expected an nginx 1 release, got %S" t.version;
    let switch = switch (Source.read t.source "auto/options") in
    let reference = Manual.index (Source.create dir) t.manuals in
    let value = Discovery.constant t.constants in
    let ids = Hashtbl.create 1024 in
    let masks = Hashtbl.create 32 in
    let locate path prefix =
      Source.read t.source path
      |> String.split_on_char '\n'
      |> List.find_index (String.starts_with ~prefix)
      |> function
      | Some i -> origin path (i + 1)
      | None -> Source.fail "Missing nginx source for %s in %s" prefix path
    in
    let parser = "src/core/ngx_conf_file.c" in
    let tokens = locate parser "ngx_conf_read_token(ngx_conf_t *cf)" in
    let handler = locate parser "ngx_conf_handler(ngx_conf_t *cf, ngx_int_t last)" in
    let other =
      form
        ~origins:[ handler ]
        ~review:
          "Any statements in file order, such as those of other modules. A list is the \
           name of one statement with its arguments."
        "statements"
        [ "value", statements () ]
        [ Argument "value" ]
    in
    let visible id =
      let _, (kind, command), context =
        List.find (fun (key, _, _) -> key = id) contexts
      in
      let seen = Hashtbl.create 512 in
      let allowed (d : Discovery.directive) =
        (d.kind = value kind || d.kind = value "NGX_CONF_MODULE")
        && d.flags land value command <> 0
        && (not (Hashtbl.mem seen d.name))
        &&
        (* the host takes the first definition for a name in this context *)
        (Hashtbl.add seen d.name ();
         true)
      in
      context, List.filter allowed t.directives
    in
    let rec visit scopes id =
      if List.exists (fun s -> s.id = id) scopes
      then scopes
      else (
        let context, directives = visible id in
        let project (d : Discovery.directive) =
          let block = d.flags land value "NGX_CONF_BLOCK" <> 0 in
          let assigns = destination directives d in
          let sequence = List.exists (fun key -> assigns = Some key) ordered in
          let rank, child, (card, identity, args, emit, note) =
            if block
            then (
              let block = inside id d in
              let rank, child =
                match block with
                | Rows -> 2, None
                | Scope child -> (if d.name = "server" then 4 else 3), Some child
              in
              rank, child, nested d block)
            else (
              let card, identity, args, emit = simple t.units d in
              (if includes d then 1 else 0), None, (card, identity, args, emit, None))
          in
          (match d.slot with
           | Mask tokens -> Hashtbl.replace masks (mask d) (tokens, d)
           | _ -> ());
          let docs = reference ~owner:d.owner ~context d.name in
          Option.iter
            (fun (doc : doc) -> ignore (Source.read t.source doc.origin.path : string))
            docs;
          let notes =
            [ note
            ; hint t.units d
            ; Option.map
                (Printf.sprintf
                   "nginx warns that this directive is deprecated. Use `%s`.")
                d.successor
            ; (if Setter.obsolete d.setter
               then Some "nginx warns about this obsolete directive and ignores it."
               else None)
            ; Option.map (Printf.sprintf "nginx needs `%s`.") (switch d.owner)
            ]
            |> List.filter_map Fun.id
          in
          let custom = if d.slot = Custom then [ d.setter.at ] else [] in
          let form =
            form
              ?identity
              ?assigns
              ?docs
              ?review:(if notes = [] then None else Some (String.concat " " notes))
              ~cardinality:(if sequence then Many else card)
              ~origins:(d.origin :: custom)
              d.name
              args
              emit
          in
          Hashtbl.add ids (d.owner, d.name) (id ^ "." ^ d.name);
          rank, child, form
        in
        let projected = List.map project directives in
        let rank n = List.filter_map (fun (r, _, f) -> if r = n then Some f else None) in
        let forms =
          rank 0 projected
          @ rank 1 projected
          @ (other :: List.concat_map (fun n -> rank n projected) [ 2; 3; 4 ])
        in
        let children = List.filter_map (fun (_, child, _) -> child) projected in
        List.fold_left visit ({ id; forms } :: scopes) children)
    in
    let scopes = visit [] "main" in
    let single id origins name kind emit =
      { id; forms = [ form ~origins name [ "value", kind ] emit ] }
    in
    let sets =
      Hashtbl.fold
        (fun id (tokens, (d : Discovery.directive)) acc ->
           single id [ d.origin ] "word" (Enum tokens) [ Argument "value" ] :: acc)
        masks
        []
    in
    let shared =
      [ single "argument" [ tokens ] "argument" argument [ Argument "value" ]
      ; single row [ handler ] "statement" (words 1) [ Argument "value"; Literal ";" ]
      ]
    in
    let rows =
      lazy
        (List.map
           (fun (d : Discovery.directive) ->
              match Hashtbl.find_all ids (d.owner, d.name) with
              | [] -> Inventory.project d.row (Outside "no block of this build reads it")
              | ids -> Inventory.project d.row (Constructor ids))
           t.directives)
    in
    ( { language = Discovery.language
      ; version = t.version
      ; compiler = Version.value
      ; url = Some ("https://github.com/nginx/nginx/blob/release-" ^ t.version)
      ; files = Source.files t.source
      ; root = "main"
      ; identifier = None
      ; grammar = Some { tokens = []; rules = []; signatures = []; text = Some text }
      ; resolve = None
      ; scopes = shared @ sets @ scopes
      ; excluded =
          List.concat_map
            (fun (id, (_, command), _) ->
               let leave owner (r : Discovery.row) =
                 if List.mem command r.flags
                 then
                   Some
                     { scope = id
                     ; name = r.name
                     ; reason = "the build leaves out " ^ owner
                     ; count = 1
                     ; origin = r.origin
                     }
                 else None
               in
               List.concat_map
                 (fun (owner, rows) -> List.filter_map (leave owner) rows)
                 t.absent)
            contexts
      }
    , rows ))
;;
