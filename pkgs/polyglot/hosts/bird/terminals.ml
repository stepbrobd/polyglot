open Polyglot

let methods_path = "obj/filter/inst-gen.c"

let methods source =
  let text = Source.read source methods_path in
  let arity = Re.Perl.compile_pat {|^method->arg_num = ([1-9][0-9]*);$|} in
  let register =
    Re.Perl.compile_pat
      {|^f_register_method\(T_[A-Z0-9_]+, "(!for_next|[A-Za-z_][A-Za-z0-9_]*)", method\);$|}
  in
  let scan (pending, bare, args) line =
    let line = String.trim line in
    let extract pattern =
      match Re.exec_opt pattern line with
      | Some m -> Re.Group.get m 1
      | None -> Source.fail "%s: unrecognized method declaration %s" methods_path line
    in
    if String.starts_with ~prefix:"method->arg_num =" line
    then (
      if pending <> None then Source.fail "missing method registration";
      Some (extract arity), bare, args)
    else if
      String.starts_with ~prefix:"f_register_method(" line
      && not (String.starts_with ~prefix:"f_register_method(enum " line)
    then (
      match pending, extract register with
      | None, _ -> Source.fail "missing method arity"
      | _, "!for_next" -> None, bare, args
      | Some "1", name -> None, name :: bare, args
      | Some _, name -> None, bare, name :: args)
    else pending, bare, args
  in
  match List.fold_left scan (None, [], []) (String.split_on_char '\n' text) with
  | None, (_ :: _ as bare), (_ :: _ as args) ->
    List.sort_uniq String.compare bare, List.sort_uniq String.compare args
  | _ -> Source.fail "incomplete method table"
;;

let operators source =
  let lexer = Source.read source Build.lexer_path in
  ignore
    (Evidence.excerpt
       source
       Build.lexer_path
       {|<CLI>(.|\n) {
  BEGIN(INITIAL);
  return CLI_MARKER;
}|});
  if
    String.includes ~affix:"INVALID_TOKEN" lexer
    || List.length (Re.all (Re.compile (Re.str "CLI_MARKER")) lexer) <> 1
  then Source.fail "unexpected BIRD lexer dispatch for a reserved terminal";
  let chars = Re.Perl.compile_pat {|\n(\[[^\n]+\]) \{\n  return yytext\[0\];\n\}|} in
  let punctuation =
    Re.all chars lexer
    |> List.map (fun m -> Re.Group.get m 1)
    |> Build.unique "BIRD punctuation rule"
    |> Re.Perl.compile_pat
  in
  (* normalize action blocks containing just a token return *)
  let block =
    Re.Perl.compile_pat
      {|\{[ \t]*\n(?:[ \t]*/\*[^\n]*\*/[ \t]*\n)*[ \t]*(return [A-Z_0-9]+;)[ \t]*\n\}|}
  in
  let simple = Re.replace block lexer ~f:(fun m -> Re.Group.get m 1) in
  let direct =
    Re.Perl.compile_pat
      {|^((?:\\[^[:alnum:][:space:]])+|[A-Za-z]+:)[ \t]+return ([A-Z_0-9]+);$|}
  in
  let read line =
    match Re.exec_opt direct (String.trim line) with
    | None -> None
    | Some m ->
      let raw = Re.Group.get m 1
      and name = Re.Group.get m 2 in
      let word =
        if raw.[0] = '\\'
        then String.init (String.length raw / 2) (fun i -> raw.[(2 * i) + 1])
        else raw
      in
      if String.length word = 1 && Re.execp punctuation word
      then Source.fail "ambiguous BIRD punctuation %S for %s" word name;
      Some (name, word)
  in
  punctuation, List.filter_map read (Build.lines simple)
;;

let alt xs = "(" ^ String.concat "|" xs ^ ")"

(* file boundaries lie between lexer tokens, including within a production *)
let fragment (grammar : Schema.grammar) =
  let classify = function
    | _, Schema.Fixed s -> Either.Right [ s ]
    | _, Choices xs -> Right xs
    | _, Pattern p -> Left p
  in
  let patterns, literals = List.partition_map classify grammar.tokens in
  let patterns = List.sort_uniq String.compare patterns in
  let covered = Lexical.compile (alt patterns) in
  let escape = function
    | ('\\' | '^') as c -> Printf.sprintf "\\%c" c
    | c -> Printf.sprintf "[%c]" c
  in
  let literal s =
    if s = "" || covered s
    then None
    else Some (String.fold_left (fun s c -> s ^ escape c) "" s)
  in
  Schema.Lexeme (alt (patterns @ List.filter_map literal (List.concat literals)))
;;

let hex = "[0-9A-Fa-f]"
let byte = hex ^ "{2}"
let raw = "(" ^ byte ^ "){10,}"
let separated = "(:" ^ byte ^ ")"

let bytes =
  alt
    [ raw
    ; byte ^ separated ^ "{9,}"
    ; "hex:" ^ alt [ "(" ^ byte ^ ")*"; byte ^ separated ^ "*" ]
    ]
;;

let up_to n piece = Printf.sprintf "(%s){0,%d}" piece n

let symbol ~quoted limit =
  let other = "[G-Zg-z_]" in
  let any = "[A-Za-z0-9_]" in
  (* a non-hex digit prevents the earlier BYTETEXT rule from matching *)
  let rest = limit - 1 in
  let nonhex =
    List.init rest (fun i ->
      Printf.sprintf "%s{%d}%s%s{0,%d}" hex i other any (rest - i - 1))
  in
  alt
    [ other ^ up_to rest any
    ; "[A-Fa-f]" ^ alt (up_to (min rest 18) hex :: up_to (rest / 2) byte :: nonhex)
    ; "'" ^ up_to (min quoted limit) "[A-Za-z0-9_.:-]" ^ "'"
    ]
;;

let spellings xs = List.concat_map (fun s -> [ s; "'" ^ s ^ "'" ]) xs

let decimal_limit n =
  let rec fixed i =
    let digit = n.[i] in
    let rest = String.length n - i - 1 in
    let exact = String.make 1 digit in
    if rest = 0
    then Printf.sprintf "[0-%c]" digit
    else if digit = '0'
    then exact ^ fixed (i + 1)
    else
      alt
        [ Printf.sprintf "[0-%c][0-9]{%d}" (Char.chr (Char.code digit - 1)) rest
        ; exact ^ fixed (i + 1)
        ]
  in
  let full = fixed 0 in
  full, alt [ Printf.sprintf "[0-9]{1,%d}" (String.length n - 1); full ]
;;

let _, u16 = decimal_limit "65535"
let full32, u32 = decimal_limit "4294967295"

(* decimal inputs of even length >= 20 are BYTETEXT *)
let number = alt [ "0{0,9}" ^ u32; "0(00){5,}" ^ full32; "0x0{0,8}" ^ hex ^ "{1,8}" ]
let decimal = "([0-9]{1,2}|[01][0-9]{2}|2[0-4][0-9]|25[0-5])"
let octet = "0*" ^ decimal
let ipv4 = octet ^ "([.]" ^ octet ^ "){3}"

(* BIRD allows :: to omit zero groups and limits the first dotted field to four digits *)
let ipv6 =
  let word = hex ^ "{1,4}" in
  let groups n = String.concat ":" (List.init n (fun _ -> word)) in
  let forms n tail =
    let right remaining =
      match tail, remaining with
      | None, 0 -> ""
      | None, k -> "(" ^ word ^ up_to (k - 1) (":" ^ word) ^ ")?"
      | Some v4, k -> up_to k (word ^ ":") ^ v4
    in
    let full = groups n ^ Option.fold ~none:"" ~some:(( ^ ) ":") tail in
    full :: List.init (n + 1) (fun i -> groups i ^ "::" ^ right (n - i))
  in
  let dotted = "0?" ^ decimal ^ "([.]" ^ octet ^ "){3}" in
  alt (forms 8 None @ forms 6 (Some dotted))
;;

let rd =
  alt [ "(0:)?0*" ^ u16 ^ ":0*" ^ u32; "(2:)?0*" ^ u32 ^ ":0*" ^ u16; ipv4 ^ ":0*" ^ u16 ]
;;

let fixed spellings name =
  let matches =
    List.filter_map (fun (t, word) -> if t = name then Some word else None) spellings
  in
  let word = Build.unique ("spelling for " ^ name) matches in
  if List.exists (fun (t, w) -> t <> name && w = word) spellings
  then Source.fail "ambiguous BIRD terminal spelling %S" word;
  Schema.Fixed word
;;

let classify ~punctuation ~literals ~constants ~max_length ~quoted ~bare ~args
  : string -> Schema.token
  = function
  | "$@" -> Fixed ""
  | "TEXT" -> Pattern (Printf.sprintf "\"[^\"\n]{0,%d}\"" quoted)
  | "CF_SYM_KNOWN" | "CF_SYM_UNDEFINED" -> Pattern (symbol ~quoted max_length)
  | "CF_SYM_METHOD_BARE" -> Choices (spellings bare)
  | "CF_SYM_METHOD_ARGS" -> Choices (spellings args)
  | "ENUM_TOKEN" -> Choices (spellings constants)
  | "BYTETEXT" -> Pattern bytes
  | "NUM" -> Pattern number
  | "MAC_" -> Pattern (byte ^ separated ^ "{5}")
  | "VPN_RD" -> Pattern rd
  | "IP4" -> Pattern ipv4
  | "IP6" -> Pattern ipv6
  | name
    when String.length name = 3
         && name.[0] = '\''
         && name.[2] = '\''
         && Re.execp punctuation (String.sub name 1 1) -> Fixed (String.sub name 1 1)
  | name -> fixed literals name
;;

let read source (build : Build.t) (evidence : Evidence.t) =
  let punctuation, operators = operators source in
  let bare, args = methods source in
  let keywords = List.map (fun (t, w, _) -> t, w) build.keywords in
  if
    List.exists
      (fun (t, _) -> List.mem t [ "CLI_MARKER"; "INVALID_TOKEN"; "END" ])
      keywords
  then Source.fail "reserved BIRD terminal registered as a keyword";
  let constants = List.map (fun (name, _, _, _) -> name) build.constants in
  (* hex conversion counts leading zeros against its sixteen-digit limit *)
  ignore
    (Evidence.excerpt
       source
       "lib/strtoul.c"
       {|bstrtoul16(const char *str, char **end)
{
  u64 out = 0;
  for (int i=0; i<=(64/4); i++) {
    switch (str[i]) {|});
  classify
    ~punctuation
    ~literals:(operators @ keywords)
    ~constants
    ~bare
    ~args
    ~max_length:evidence.max_length
    ~quoted:evidence.text_length
;;
