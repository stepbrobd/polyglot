open Polyglot
open Polyglot_bison

let implementation = function
  | "direct" -> "nest/rt-dev.c", "device"
  | "kernel" -> "sysdep/unix/krt.c", "unix_kernel"
  | "device" -> "sysdep/unix/krt.c", "unix_iface"
  | word -> Printf.sprintf "proto/%s/%s.c" word word, word
;;

let allocation source word (r : Grammar.rule) =
  let path, name = implementation word in
  let direct = Printf.sprintf "proto_config_new(&proto_%s," name in
  let via stem =
    let assignment =
      Printf.sprintf "%s_cf = (struct %s_config *) %s class);" stem stem direct
    in
    stem ^ "_init_config($1)", [ Evidence.excerpt source path assignment ]
  in
  let call, evidence =
    match word with
    | "device" -> via "kif"
    | "kernel" -> via "krt"
    | _ -> direct ^ "$1)", []
  in
  let initial =
    match r.midrules with
    | [] -> Build.code r
    | first :: _ -> Build.compact (Polyglot_c.active first)
  in
  if not (String.starts_with ~prefix:("this_proto=" ^ call ^ ";") initial)
  then Source.fail "unknown BIRD protocol allocation in %s" (Grammar.describe r);
  evidence
;;

type t =
  { copy : Schema.origin option
  ; mask : (string * Schema.origin) option
  }

(* A registration can contain conditionally compiled fields. Do not
   infer a capability from a branch the compiler could have skipped. *)
let lines source path =
  let branch = Re.Perl.compile_pat {|^#\s*(if|endif)|} in
  let classify depth (n, line) =
    let depth =
      match Re.exec_opt branch line with
      | None -> depth
      | Some m -> if Re.Group.get m 1 = "if" then depth + 1 else depth - 1
    in
    depth, (n, depth, line)
  in
  Source.read source path
  |> Polyglot_c.active
  |> Build.lines
  |> List.mapi (fun n line -> n + 1, String.trim line)
  |> List.fold_left_map classify 0
  |> snd
;;

(* sysdep/config.h also encloses its types in #ifndef MACROS_ONLY *)
let typedef source path expected =
  let depth = if path = "sysdep/config.h" then 2 else 1 in
  lines source path
  |> List.filter_map (fun (n, level, line) ->
    if Build.compact line <> Build.compact expected
    then None
    else if level <> depth
    then Source.fail "conditional BIRD typedef in %s at %d" path n
    else Some (Schema.origin path n))
  |> Build.unique expected
;;

let btime source =
  [ typedef source "lib/birdlib.h" "typedef s64 btime;"
  ; typedef source "sysdep/config.h" "typedef int64_t s64;"
  ]
;;

(* macros have a single enclosing include guard *)
let macros source path names =
  let pattern = Re.Perl.compile_pat ("^#\\s*(define|undef)\\s+(" ^ names ^ ")\\b(.*)$") in
  lines source path
  |> List.filter_map (fun (n, depth, line) ->
    Option.map
      (fun m ->
         if depth <> 1 || Re.Group.get m 1 <> "define"
         then Source.fail "conditional BIRD macro at %s:%d" path n;
         Re.Group.get m 2, (String.trim (Re.Group.get m 3), Schema.origin path n))
      (Re.exec_opt pattern line))
  |> Build.lookup
;;

let read source word =
  let path, name = implementation word in
  let header = "struct protocol proto_" ^ name ^ " = {" in
  let lines = lines source path in
  let first =
    List.filter_map (fun (n, _, line) -> if line = header then Some n else None) lines
    |> Build.unique header
  in
  let field = Re.Perl.compile_pat {|^\.(copy_config|channel_mask)\s*=\s*([^,]+),?$|} in
  let fail n = Source.fail "ambiguous BIRD protocol registration at %s:%d" path n in
  let rec scan fields = function
    | [] -> Source.fail "unterminated %s in %s" header path
    | (n, _, "};") :: _ when n > first -> fields
    | (n, depth, line) :: rest ->
      let fields =
        if n <= first
        then fields
        else (
          match Re.exec_opt field line with
          | Some m ->
            let key = Re.Group.get m 1 in
            if depth <> 0 || List.mem_assoc key fields then fail n;
            (key, (Re.Group.get m 2, Schema.origin path first ~last:n)) :: fields
          | None ->
            if
              List.exists
                (fun affix -> String.includes ~affix line)
                [ ".copy_config"; ".channel_mask" ]
            then fail n;
            fields)
      in
      scan fields rest
  in
  let fields = scan [] lines in
  let copy =
    match List.assoc_opt "copy_config" fields with
    | None | Some (("NULL" | "0"), _) -> None
    | Some (hook, _) when word = "bgp" && hook <> "bgp_copy_config" ->
      Source.fail "unknown BGP configuration copy callback %s" hook
    | Some (hook, at) when Re.execp (Re.Perl.compile_pat {|^[a-z_][a-z0-9_]*$|}) hook ->
      Some at
    | Some (_, at) -> fail at.last
  in
  { copy; mask = List.assoc_opt "channel_mask" fields }
;;

(* net.h defines a bit per network and aliases for unions of those bits *)
let networks source (build : Build.t) =
  let net = "lib/net.h" in
  let check =
    Evidence.excerpt
      source
      net
      {|static inline int net_val_match(u8 type, u32 mask)
{ return !!((1 << type) & mask); }|}
  in
  let definition = macros source net {|NB_\w+|} in
  let kernel =
    lazy
      (if not (List.mem_assoc "sysdep/linux/netlink.Y" build.sources)
       then Source.fail "unknown kernel channel capabilities";
       let path = "sysdep/cf/linux.h" in
       let flag =
         Re.Perl.compile_pat {|^#\s*(define|undef)\s+CONFIG_IP6_SADR_KERNEL\b|}
       in
       let at =
         lines source path
         |> List.filter_map (fun (n, depth, line) ->
           if not (Re.execp flag line)
           then None
           else if depth = 0 && line = "#define CONFIG_IP6_SADR_KERNEL"
           then Some (Schema.origin path n)
           else Source.fail "conditional kernel channel at %s:%d" path n)
         |> Build.unique "CONFIG_IP6_SADR_KERNEL"
       in
       [ at
       ; Evidence.excerpt
           source
           "sysdep/unix/krt.c"
           {|#ifdef CONFIG_IP6_SADR_KERNEL
#define MAYBE_IP6_SADR NB_IP6_SADR
#else
#define MAYBE_IP6_SADR 0
#endif

#ifdef HAVE_MPLS_KERNEL
#define MAYBE_MPLS NB_MPLS
#else
#define MAYBE_MPLS 0
#endif|}
       ])
  in
  let shift = Re.Perl.compile_pat {|^\(1 << (NET_\w+)\)$|} in
  let rec expand stack text =
    let member macro =
      if List.mem macro stack then Source.fail "recursive channel mask %s" macro;
      let nested = macro :: stack in
      match macro with
      | "MAYBE_IP6_SADR" ->
        List.map
          (fun (bit, at) -> bit, Lazy.force kernel @ at)
          (expand nested "NB_IP6_SADR")
      | "MAYBE_MPLS" -> [ "MAYBE_MPLS", Lazy.force kernel ]
      | _ ->
        let expr, at = definition macro in
        (match Re.exec_opt shift expr with
         | Some m -> [ Re.Group.get m 1, [ at ] ]
         | None when expr = "0xffffffff" -> [ "*", [ at ] ]
         | None ->
           List.map (fun (bit, origins) -> bit, at :: origins) (expand nested expr))
    in
    let trim s = String.trim s in
    let s = trim text in
    let s =
      if String.starts_with ~prefix:"(" s && String.ends_with ~suffix:")" s
      then String.sub s 1 (String.length s - 2)
      else s
    in
    String.split_on_char '|' s |> List.concat_map (fun v -> member (trim v))
  in
  fun text ->
    let choices = expand [] text in
    fun bit ->
      if bit = "NET_MPLS" && List.mem_assoc "MAYBE_MPLS" choices
      then Source.fail "conditional kernel MPLS channel needs configured evidence";
      List.find_map
        (fun (network, evidence) ->
           if network = "*" || network = bit then Some (check :: evidence) else None)
        choices
;;

let channels source networks =
  let guards =
    [ Evidence.excerpt
        source
        "nest/proto.c"
        "return channel_config_new(cc, name, net_type, proto);"
    ; Evidence.excerpt
        source
        "nest/proto.c"
        {|if (!net_val_match(net_type, proto->protocol->channel_mask))
  cf_error("Unsupported channel type");

if (proto->net_type && (net_type != proto->net_type) && (net_type != NET_MPLS) && (net_type != NET_NEIGHBOR))
  cf_error("Different channel type");|}
    ]
  in
  fun registration ->
    let text, at =
      match registration.mask with
      | Some mask -> mask
      | None -> Source.fail "missing protocol channel mask"
    in
    let available = networks text in
    fun bit -> Option.map (fun origins -> (at :: guards) @ origins) (available bit)
;;
