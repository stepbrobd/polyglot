open Polyglot
open Schema

let detect_version ?major source =
  let version = String.trim (Source.read source "VERSION") in
  if not (Re.execp (Re.Perl.compile_pat {|^[0-9]+\.[0-9][a-zA-Z0-9.+_-]*$|}) version)
  then Source.fail "invalid BIRD VERSION %S" version;
  Option.iter
    (fun expected ->
       if not (String.starts_with ~prefix:(string_of_int expected ^ ".") version)
       then Source.fail "expected BIRD %d, found %s" expected version)
    major;
  version
;;

let uncomment path text =
  match Filename.extension path with
  | ".c" | ".h" -> Polyglot_c.active ~keep_literals:true text
  | _ -> text
;;

(* the reviewed fragments are identical across releases but move between lines *)
let section ?active path text =
  let active =
    match active with
    | Some s -> s
    | None -> uncomment path text
  in
  let active = Array.of_list (String.split_on_char '\n' active) in
  let lines = Array.of_list (String.split_on_char '\n' text) in
  fun start size digest ->
    let find i line =
      if
        String.trim line <> start
        || String.trim active.(i) = ""
        || i + size > Array.length lines
      then None
      else (
        let excerpt = Array.sub lines i size |> Array.to_list |> String.concat "\n" in
        if Source.digest excerpt = digest
        then Some (origin path (i + 1) ~last:(i + size))
        else None)
    in
    Array.mapi find lines
    |> Array.to_list
    |> List.filter_map Fun.id
    |> Build.unique (path ^ " section " ^ start)
;;

let fragment path text expected =
  let normalize = Re.replace_string (Re.Perl.compile_pat {|[ \t]+|}) ~by:" " in
  let lines text =
    String.split_on_char '\n' text |> List.map (fun s -> normalize (String.trim s))
  in
  let expected = lines (uncomment path expected) in
  let size = List.length expected in
  let rec search line spans = function
    | [] -> Build.unique (path ^ " section " ^ List.hd expected) spans
    | head :: tail as rest ->
      let spans =
        if head = List.hd expected && List.take size rest = expected
        then origin path line ~last:(line + size - 1) :: spans
        else spans
      in
      search (line + 1) spans tail
  in
  search 1 [] (lines text)
;;

let excerpt source path = fragment path (uncomment path (Source.read source path))

(* parser helpers are in the C prelude, outside the joined productions *)
let prelude source ~path ~name expected =
  let branch =
    Re.Perl.compile_pat ({|^\s*#\s*(?:if|(?:define|undef)\s+|} ^ name ^ {|\b)|})
  in
  let check path sep =
    let header =
      match String.split_first ~sep (Source.read source path) with
      | None -> Source.fail "missing BIRD prelude in %s" path
      | Some (text, _) -> Polyglot_c.active ~path text
    in
    List.iteri
      (fun i line ->
         if Re.execp branch line
         then
           Source.fail
             "%s:%d: conditional BIRD prelude prevents checking %s"
             path
             (i + 1)
             name)
      (Build.lines header);
    fragment path header expected
  in
  check path "\nCF_DECLS", check Build.grammar_path "\n%}"
;;

let lexer_section (lexer : Lexer.t) =
  section ~active:lexer.source.active Build.lexer_path lexer.source.text
;;

let lexer_excerpt (lexer : Lexer.t) = fragment Build.lexer_path lexer.source.active
let member source path = Polyglot_c.member ~path (Source.read source path)

let limit path text name =
  let pattern =
    Re.Perl.compile_pat ("^#define\\s+" ^ name ^ "\\s+([1-9][0-9]*|0[xX][a-fA-F0-9]+)$")
  in
  text
  |> String.split_on_char '\n'
  |> List.mapi (fun n line ->
    Option.map
      (fun groups ->
         let digits = Re.Group.get groups 1 in
         match int_of_string_opt digits with
         | Some limit when limit > 0 -> limit, origin path (n + 1)
         | _ -> Source.fail "invalid %s %s" name digits)
      (Re.exec_opt pattern (String.trim line)))
  |> List.filter_map Fun.id
  |> Build.unique name
;;

let bound source path = limit path (uncomment path (Source.read source path))

type t =
  { lexer : Lexer.t
  ; word : origin list
  ; number : origin
  ; quoted : origin list
  ; text_length : int
  ; address : origin
  ; ipv6 : origin list
  ; max_length : int
  ; bounds : origin list
  ; device : origin
  }

let read source =
  let review path = section path (Source.read source path) in
  let lexer = Lexer.read (Source.read source Build.lexer_path) in
  let lex = lexer_section lexer in
  let buffer, size = limit Build.lexer_path lexer.source.active "QUOTED_BUFFER_SIZE" in
  let max_length, limit = bound source "conf/conf.h" "SYM_MAX_LEN" in
  let initialization =
    lexer_excerpt
      lexer
      {|static char quoted_buffer_data[QUOTED_BUFFER_SIZE];
static inline void quoted_buffer_init(void) {
  quoted_buffer.used = 0;
  quoted_buffer.size = QUOTED_BUFFER_SIZE;
  quoted_buffer.data = quoted_buffer_data;
}|}
  in
  { lexer
  ; word =
      [ lex
          "ALPHA [a-zA-Z_]"
          4
          "2eb5aed130be97c90211a8747331cea215e1c52a6a47fc63599c93a95f0db9f2"
      ; lex
          "({ALPHA}{ALNUM}*) {"
          3
          "dc916775bfa4a9556f36cb8cc2877345266a8f9b53812f792418ee10f8065f4c"
      ; lex
          "cf_lex_symbol(const char *data)"
          22
          "db82006276185ab9f95f35bf601acf6671d9e9f7a0d253c62e0798f4047f36b7"
      ]
  ; number =
      lex
        "{DIGIT}+ {"
        10
        "a0dcc21429d57a70db7f6ef014b1314768646e216e43bdcca94774c8f4c01048"
  ; text_length = buffer - 1
  ; quoted =
      [ size
      ; initialization
      ; lex
          {|["] {|}
          15
          "104690b349359279e3fd7c71d8357267dc8b5edcba6fc93df526e5255f576d45"
      ]
  ; address =
      lex
        {|{DIGIT}+\.{DIGIT}+\.{DIGIT}+\.{DIGIT}+ {|}
        5
        "c4aa24f7606fab6020e38343ba5d084353aef31e1ade30dd1e3907627fcbd764"
  ; ipv6 =
      [ lex
          {|({XIGIT}*::|({XIGIT}*:){3,})({XIGIT}*|{DIGIT}+\.{DIGIT}+\.{DIGIT}+\.{DIGIT}+) {|}
          5
          "71e550bf8696bcd7261365da9b346230daf8a748dc3a18feec9cc850fde7dfa1"
      ; review
          "lib/ip.c"
          "ip6_pton(const char *a, ip6_addr *o)"
          87
          "9b2914ce30f28ec67021dec4a984f11d32658b3e2f6b7b5b1cb0188067bf6ef5"
      ]
  ; max_length
  ; bounds =
      [ lex
          "uint l = strlen(c);"
          3
          "ca8dd64368d2d5ced08ccaf6a47a3e201f076f130502272eb3c1819ffbceb1e9"
      ; limit
      ; lexer_excerpt
          lexer
          {|['] {
  BEGIN(APOSTROPHED);
  quoted_buffer_init();
}

<APOSTROPHED>{ALNUM}|[-]|[.:] BUFFER_PUSH(quoted_buffer) = yytext[0];
<APOSTROPHED>\n cf_error("Unterminated symbol");
<APOSTROPHED><<EOF>> cf_error("Unterminated symbol");
<APOSTROPHED>['] {
  BEGIN(INITIAL);
  BUFFER_PUSH(quoted_buffer) = 0;
  return cf_lex_symbol(quoted_buffer_data);
}
<APOSTROPHED>. cf_error("Invalid character in apostrophed symbol");|}
      ; lexer_excerpt
          lexer
          "({XIGIT}{2}){10,}|{XIGIT}{2}(:{XIGIT}{2}){9,}|hex:({XIGIT}{2}*|{XIGIT}{2}(:{XIGIT}{2})*) \
           {"
      ]
  ; device =
      review
        "sysdep/unix/krt.c"
        "kif_init_config(int class)"
        5
        "39c1bffbf3b12a76606594020b7787daeefc1fd8f378f660f7b5c28d53a8969b"
  }
;;

let nonzero source =
  let check = excerpt source "lib/ip.h" in
  [ check "#define ipa_from_ip4(x) _MI6(0,0,0xffff,_I(x))"
  ; check "#define ipa_nonzero(x) ip6_nonzero(x)"
  ; check
      {|static inline int ip6_nonzero(ip6_addr a)
{ return _I0(a) || _I1(a) || _I2(a) || _I3(a); }|}
  ]
;;

(* the parser evaluates a constant before it checks the type *)
let constant build evidence lhs (tag, field) =
  let rule = Build.rule build in
  [ rule
      lhs
      "conf_expr"
      ~action:(Printf.sprintf "cf_assert_type($1, %s); $$ = $1.val.%s;" tag field)
  ; rule
      "conf_expr"
      "symbol_known"
      ~action:
        {|/* If the symbol is not a constant, we pass empty f_val and fail later on type check */
     $$ = (($1->class & ~0xff) == SYM_CONSTANT) ? *$1->val : (struct f_val) {};|}
  ; Build.plain build "symbol_known" "CF_SYM_KNOWN"
  ]
  @ evidence.bounds
;;

let addresses build evidence =
  [ Build.rule build "ipa" "IP4" ~action:"$$ = ipa_from_ip4($1);"
  ; Build.rule build "ipa" "IP6" ~action:"$$ = ipa_from_ip6($1);"
  ; evidence.address
  ]
  @ evidence.ipv6
;;
