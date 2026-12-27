open Polyglot
open Schema

(* The two headers bind different symbol classes. Both may copy a prior
   declaration of the same protocol type. *)
type header =
  | Protocol
  | Template

let name_rule build named =
  let lhs, bind, parent =
    if named
    then
      ( "symbol"
      , {|cf_define_symbol(new_config, $1, this_proto->class, proto, this_proto);
     this_proto->name = $1->name;|}
      , "$3" )
    else
      ( ""
      , {|struct symbol *s = cf_default_name(new_config, this_proto->protocol->template, &this_proto->protocol->name_counter);
     s->class = this_proto->class;
     s->proto = this_proto;
     this_proto->name = s->name;|}
      , "$2" )
  in
  let plain = Build.rule build "proto_name" lhs ~action:bind in
  let copy () =
    let action =
      Printf.sprintf
        {|if ((%s->class != SYM_TEMPLATE) && (%s->class != SYM_PROTO)) cf_error("Template or protocol name expected");

     %s

     proto_copy_config(this_proto, %s->proto);|}
        parent
        parent
        bind
        parent
    in
    Build.rule build "proto_name" (String.trim (lhs ^ " FROM CF_SYM_KNOWN")) ~action
  in
  plain, copy
;;

let initial_state source build =
  let start = Build.find build "bgp_proto_start" "proto_start BGP" in
  let observed =
    Re.Perl.compile_pat
      {|(?:this_proto->disabled|BGP_CFG->c\.disabled|BGP_CFG->(?:local_as|local_ip|local_port|remote_as|remote_ip|remote_port|peer_type|multihop|hold_time|connect_delay_time))\b[^;]*;|}
  in
  let writes =
    Re.all observed (Option.value ~default:"" start.action)
    |> List.map (fun m -> Re.Group.get m 0)
  in
  if
    writes
    <> [ "BGP_CFG->local_port = BGP_PORT;"
       ; "BGP_CFG->remote_port = BGP_PORT;"
       ; "BGP_CFG->multihop = -1;"
       ; "BGP_CFG->hold_time = 240;"
       ; "BGP_CFG->connect_delay_time = 5;"
       ]
  then Source.fail "unexpected BGP initial state";
  let config = Evidence.excerpt source "proto/bgp/config.Y" in
  let bgp = Evidence.excerpt source "proto/bgp/bgp.c" in
  [ start.origin
  ; config "this_proto = proto_config_new(&proto_bgp, $1);"
  ; Evidence.excerpt
      source
      "conf/conf.h"
      "#define cfg_allocz(size) lp_allocz(cfg_mem, size)"
  ; Evidence.excerpt
      source
      "nest/proto.c"
      {|proto_config_new(struct protocol *pr, int class)
{
  struct proto_config *cf = cfg_allocz(pr->config_size);

  if (class == SYM_PROTO)
    add_tail(&new_config->protos, &cf->n);

  cf->global = new_config;
  cf->protocol = pr;
  cf->name = pr->name;
  cf->class = class;
  cf->debug = new_config->proto_default_debug;
  cf->mrtdump = new_config->proto_default_mrtdump;|}
  ; Evidence.excerpt source "proto/bgp/bgp.h" "#define BGP_PORT 179"
  ; Evidence.excerpt
      source
      "proto/bgp/bgp.h"
      {|unsigned connect_delay_time; /* Minimum delay between connect attempts */
unsigned connect_retry_time; /* Timeout for connect attempts */
unsigned hold_time;|}
  ; Evidence.excerpt
      source
      "nest/config.Y"
      {|proto_postconfig(void)
{
  CALL(this_proto->protocol->postconfig, this_proto);
  this_channel = NULL;
  this_proto = NULL;
}|}
  ; bgp ".postconfig = bgp_postconfig,"
  ; bgp
      {|if (!cf->remote_as && !cf->peer_type)
    cf_error("Remote AS number (or peer type) must be set");

  if ((cf->peer_type == BGP_PT_INTERNAL) && !internal)
    cf_error("IBGP cannot have different ASNs");

  if ((cf->peer_type == BGP_PT_EXTERNAL) && internal)
    cf_error("EBGP cannot have the same ASNs");|}
  ; Build.rule build "bgp_proto" "bgp_proto DIRECT ';'" ~action:"BGP_CFG->multihop = 0;"
  ; Build.rule
      build
      "bgp_proto"
      "bgp_proto MULTIHOP ';'"
      ~action:"BGP_CFG->multihop = 64;"
  ; bgp
      {|if (!cf->remote_as && (cf->peer_type == BGP_PT_INTERNAL))
    cf->remote_as = cf->local_as;

  int internal = (cf->local_as == cf->remote_as);
  int interior = internal || cf->confederation_member;

  /* EBGP direct by default, IBGP multihop by default */
  if (cf->multihop < 0)
    cf->multihop = internal ? 64 : 0;|}
  ]
;;

let copy_evidence source =
  let section path = Evidence.section path (Source.read source path) in
  let bgp = section "proto/bgp/bgp.c" in
  [ section
      "nest/proto.c"
      "proto_copy_config(struct proto_config *dest, struct proto_config *src)"
      37
      "b75ed2f988db4905bb462558b47b0c7a800d6bcc03bcbfa8647589a222d80cfb"
  ; bgp
      "bgp_copy_config(struct proto_config *dest, struct proto_config *src)"
      13
      "184366053dff9583222ceb1fc83bdbeadcb18f38b51e1902f746fde760a96ba3"
  ; bgp
      "if (cf->c.class == SYM_TEMPLATE)"
      2
      "55934be8bda92372abd6b2db3f28d4718ad04c39293384a45b7f4928684f6adc"
  ]
;;

let derive source build (evidence : Evidence.t) ~manual ~root =
  let max_length = evidence.max_length in
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let from, spelling = keyword "FROM" in
  let copy = copy_evidence source @ initial_state source build in
  let generated_name =
    Evidence.section
      Build.lexer_path
      (Source.read source Build.lexer_path)
      "cf_default_name(struct config *conf, char *template, int *counter)"
      17
      "312d44027b7c46a9e42ed4a8d965aa7426e8be1e3bc80d0ff582e5faaf1eaa3c"
  in
  let variants make =
    List.concat_map
      (fun named -> List.map (make named) [ Template; Protocol ])
      [ true; false ]
  in
  let header named kind protocol lhs ~cardinality ~origins ~review args body =
    let token, action =
      match kind with
      | Protocol -> "PROTOCOL", "$$ = SYM_PROTO;"
      | Template -> "TEMPLATE", "$$ = SYM_TEMPLATE;"
    in
    let class_, class_word = keyword token in
    let word, proto_word = keyword protocol in
    let name = (if named then "" else "anonymous-") ^ class_ ^ "-" ^ word in
    let start = lhs ^ "_start" in
    let binding, _ = name_rule build named in
    let origins =
      [ rule "proto" (lhs ^ " '}'")
      ; rule lhs (start ^ " proto_name '{'")
      ; rule start ("proto_start " ^ protocol)
      ; rule "conf" "proto" ~action:"proto_postconfig();"
      ; rule "proto_start" token ~action
      ; binding
      ; class_word
      ; proto_word
      ]
      @ origins
      @ evidence.word
      @ root
    in
    let identity, args, body, origins =
      if named
      then
        ( Some "name"
        , ("name", Identifier { max_length }) :: args
        , Literal " " :: Argument "name" :: body
        , (rule "symbol" "CF_SYM_UNDEFINED" :: evidence.bounds) @ origins )
      else (
        let file =
          if protocol = "DEVICE" then "sysdep/unix/krt.c" else "proto/bgp/bgp.c"
        in
        let pattern =
          Evidence.excerpt source file (Printf.sprintf {|.template = "%s%%d",|} word)
        in
        None, args, body, generated_name :: pattern :: origins)
    in
    form
      ?identity
      ~cardinality
      ~origins
      ~review
      ~docs:(manual word)
      name
      args
      (Literal (class_ ^ " " ^ word) :: body)
  in
  let devices =
    variants (fun named kind ->
      header
        named
        kind
        "DEVICE"
        "kif_proto"
        ~cardinality:Optional
        ~origins:[ evidence.device ]
        ~review:"BIRD accepts at most one device declaration, including templates."
        []
        [ Literal " { }" ])
  in
  let peers =
    variants (fun named kind ->
      let _, inherited = name_rule build named in
      let targets = [ "root.template-bgp"; "root.protocol-bgp" ] in
      let parent =
        Optional_arg { prefix = " " ^ from ^ " "; item = Symbol { max_length; targets } }
      in
      header
        named
        kind
        "BGP"
        "bgp_proto"
        ~cardinality:Many
        ~origins:((inherited () :: spelling :: copy) @ evidence.bounds)
        ~review:
          "Copy a named BGP protocol or template before applying the body. Protocols \
           include the results of BIRD postconfiguration."
        [ "from", parent; "body", Block "bgp" ]
        [ Argument "from"; Literal " {\n"; Argument "body"; Literal "\n}" ])
  in
  devices, peers
;;
