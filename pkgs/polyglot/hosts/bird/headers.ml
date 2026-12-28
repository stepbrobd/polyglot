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
  let fail () = Source.fail "unexpected BGP initial state" in
  let remove code statement =
    match String.split_first ~sep:statement code with
    | Some (before, after) -> before ^ after
    | None -> fail ()
  in
  let rest =
    List.fold_left
      remove
      (Build.code start)
      [ "this_proto=proto_config_new(&proto_bgp,$1);"
      ; "BGP_CFG->local_port=BGP_PORT;"
      ; "BGP_CFG->remote_port=BGP_PORT;"
      ; "BGP_CFG->multihop=-1;"
      ; "BGP_CFG->hold_time=240;"
      ; "BGP_CFG->connect_delay_time=5;"
      ]
  in
  if not (Writes.neutral (Writes.aliases source) rest) then fail ();
  let config = Evidence.excerpt source "proto/bgp/config.Y" in
  let bgp = Evidence.excerpt source "proto/bgp/bgp.c" in
  [ config "this_proto = proto_config_new(&proto_bgp, $1);"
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

let layout ~named ~from ~id ~prefix ~scope =
  let args = [ "body", Block scope ] in
  let body = [ Literal " {\n"; Argument "body"; Literal "\n}" ] in
  let args, body =
    match from with
    | None -> args, body
    | Some word ->
      let targets = [ "root.template-" ^ id; "root.protocol-" ^ id ] in
      let arg = optional ~prefix:(" " ^ word ^ " ") (Symbol targets) in
      ("from", arg) :: args, Argument "from" :: body
  in
  if named
  then
    ( Some "name"
    , ("name", Schema.identifier ()) :: args
    , Literal (prefix ^ " ") :: Argument "name" :: body )
  else None, args, Literal prefix :: body
;;

let derive source build (evidence : Evidence.t) ~manual ~root =
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let from, spelling = keyword "FROM" in
  let generated_name =
    Evidence.lexer_section
      evidence.lexer
      "cf_default_name(struct config *conf, char *template, int *counter)"
      17
      "312d44027b7c46a9e42ed4a8d965aa7426e8be1e3bc80d0ff582e5faaf1eaa3c"
  in
  let headers = Protocols.headers source build in
  (* choose a stable representative for variants with the same body and network *)
  let key (p : Protocols.t) = p.sequence, p.network in
  let rank (p : Protocols.t) = String.length p.id, p.id in
  let bodies =
    List.sort (fun a b -> compare (rank a) (rank b)) headers
    |> List.sort_uniq (fun a b -> compare (key a) (key b))
  in
  let registrations =
    headers
    |> List.map (fun (p : Protocols.t) -> List.hd p.words)
    |> List.sort_uniq String.compare
    |> List.map (fun name -> name, Registration.read source name)
  in
  let registration name = List.assoc name registrations in
  let declarations (proto : Protocols.t) =
    let id = proto.id in
    let word = List.hd proto.words in
    let docs = Manual.protocol manual word in
    let cardinality, extra, inherited, review =
      match id with
      | "device" ->
        ( Optional
        , [ evidence.device ]
        , None
        , "BIRD accepts at most one device declaration, including templates." )
      | "bgp" ->
        ( Many
        , []
        , (match (registration word).copy with
           | Some at -> Some ((at :: copy_evidence source) @ initial_state source build)
           | None -> Source.fail "missing BGP configuration copy callback")
        , "Copy a BGP protocol or template before applying the body. References to \
           generated names need an explicit declaration order. Protocols include the \
           results of BIRD postconfiguration." )
      | _ ->
        ( Many
        , []
        , Option.map (fun at -> [ at ]) (registration word).copy
        , "Use explicit ordering when one option depends on another. BIRD checks the \
           required companions, ranges and protocol context." )
    in
    let header named kind =
      let token, action =
        match kind with
        | Protocol -> "PROTOCOL", "$$ = SYM_PROTO;"
        | Template -> "TEMPLATE", "$$ = SYM_TEMPLATE;"
      in
      let class_, class_word = keyword token in
      let name = (if named then "" else "anonymous-") ^ class_ ^ "-" ^ id in
      let binding, parent = name_rule build named in
      let review =
        if named
        then review
        else
          Printf.sprintf
            "BIRD accepts this declaration without a name and allocates one such as \
             `%s1`. Named declarations use their name as the key, so this one is kept \
             apart. Prefer a name, which takes the same settings and does not change \
             when another declaration is added. %s"
            word
            review
      in
      let origins =
        [ rule "conf" "proto" ~action:"proto_postconfig();"
        ; rule "proto_start" token ~action
        ; binding
        ; class_word
        ]
        @ extra
        @ evidence.word
        @ root
      in
      let origins =
        match inherited with
        | None -> origins
        | Some hooks -> (parent () :: spelling :: hooks) @ evidence.bounds @ origins
      in
      let origins =
        if named
        then (rule "symbol" "CF_SYM_UNDEFINED" :: evidence.bounds) @ origins
        else (
          let file = if id = "device" then "sysdep/unix/krt.c" else "proto/bgp/bgp.c" in
          let pattern =
            Evidence.excerpt source file (Printf.sprintf {|.template = "%s%%d",|} word)
          in
          generated_name :: pattern :: origins)
      in
      let identity, args, emit =
        layout
          ~named
          ~id
          ~from:(Option.map (Fun.const from) inherited)
          ~prefix:(String.concat " " (class_ :: proto.words))
          ~scope:(List.find (fun b -> key b = key proto) bodies).id
      in
      form
        ?identity
        ~cardinality
        ~origins:(proto.origins @ origins)
        ~review
        ~docs
        name
        args
        emit
    in
    let variants named = List.map (header named) [ Template; Protocol ] in
    match id with
    | "device" | "bgp" -> variants true @ variants false
    | _ -> variants true
  in
  let selected name =
    List.filter (fun (p : Protocols.t) -> p.id = name) headers
    |> Build.unique ("header " ^ name)
    |> declarations
  in
  let other =
    headers
    |> List.filter (fun (p : Protocols.t) -> p.id <> "bgp" && p.id <> "device")
    |> List.concat_map declarations
  in
  let bgp = Build.has_bgp build.rules in
  if bgp <> List.exists (fun (h : Protocols.t) -> h.id = "bgp") headers
  then Source.fail "inconsistent BGP protocol and header";
  let bgp = if bgp then selected "bgp" else [] in
  selected "device", bgp, other, bodies, registration
;;
