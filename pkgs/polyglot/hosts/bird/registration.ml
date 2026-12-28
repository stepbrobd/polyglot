open Polyglot
open Polyglot_bison

let implementation = function
  | "direct" -> "nest/rt-dev.c", "device"
  | "kernel" -> "sysdep/unix/krt.c", "unix_kernel"
  | "device" -> "sysdep/unix/krt.c", "unix_iface"
  | word -> Printf.sprintf "proto/%s/%s.c" word word, word
;;

type t =
  { copy : Schema.origin option
  ; mask : (string * Schema.origin) option
  }

(* A registration can contain conditionally compiled fields. Do not
   infer a capability from a branch the compiler could have skipped. *)
let read source word =
  let path, name = implementation word in
  let header = "struct protocol proto_" ^ name ^ " = {" in
  let lines =
    Source.read source path
    |> Grammar.without_comments
    |> Build.lines
    |> List.mapi (fun n line -> n + 1, String.trim line)
  in
  let first =
    List.filter_map (fun (n, line) -> if line = header then Some n else None) lines
    |> Build.unique header
  in
  let branch = Re.Perl.compile_pat {|^#\s*(if|endif)|} in
  let field = Re.Perl.compile_pat {|^\.(copy_config|channel_mask)\s*=\s*([^,]+),?$|} in
  let fail n = Source.fail "ambiguous BIRD protocol registration at %s:%d" path n in
  let rec scan depth fields = function
    | [] -> Source.fail "unterminated %s in %s" header path
    | (n, "};") :: _ when n > first -> fields
    | (n, line) :: rest ->
      let depth =
        match Re.exec_opt branch line with
        | None -> depth
        | Some m -> if Re.Group.get m 1 = "if" then depth + 1 else depth - 1
      in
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
      scan depth fields rest
  in
  let fields = scan 0 [] lines in
  let copy =
    match List.assoc_opt "copy_config" fields with
    | None | Some (("NULL" | "0"), _) -> None
    | Some (hook, at) when Re.execp (Re.Perl.compile_pat {|^[a-z_][a-z0-9_]*$|}) hook ->
      Some at
    | Some (_, at) -> fail at.last
  in
  { copy; mask = List.assoc_opt "channel_mask" fields }
;;

(* net.h defines a bit per network and aliases for unions of those bits *)
let channels source (build : Build.t) =
  let net = "lib/net.h" in
  let guards =
    [ Evidence.excerpt
        source
        net
        {|static inline int net_val_match(u8 type, u32 mask)
{ return !!((1 << type) & mask); }|}
    ; Evidence.excerpt
        source
        "nest/proto.c"
        {|if (!net_val_match(net_type, proto->protocol->channel_mask))
  cf_error("Unsupported channel type");

if (proto->net_type && (net_type != proto->net_type) && (net_type != NET_MPLS) && (net_type != NET_NEIGHBOR))
  cf_error("Different channel type");|}
    ]
  in
  let definitions =
    let define = Re.Perl.compile_pat {|^#define\s+(NB_\w+)\s+(.+)$|} in
    Source.read source net
    |> Grammar.without_comments
    |> Build.lines
    |> List.filter_mapi (fun n line ->
      Option.map
        (fun m ->
           Re.Group.get m 1, (String.trim (Re.Group.get m 2), Schema.origin net (n + 1)))
        (Re.exec_opt define line))
  in
  let kernel =
    lazy
      (if not (List.mem_assoc "sysdep/linux/netlink.Y" build.sources)
       then Source.fail "unknown kernel channel capabilities";
       [ Evidence.excerpt source "sysdep/cf/linux.h" "#define CONFIG_IP6_SADR_KERNEL"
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
        let expr, at =
          List.filter_map
            (fun (key, v) -> if key = macro then Some v else None)
            definitions
          |> Build.unique ("channel mask " ^ macro)
        in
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
  fun registration ->
    let text, at =
      match registration.mask with
      | Some mask -> mask
      | None -> Source.fail "missing protocol channel mask"
    in
    let choices = expand [] text in
    fun bit ->
      if bit = "NET_MPLS" && List.mem_assoc "MAYBE_MPLS" choices
      then Source.fail "conditional kernel MPLS channel needs configured evidence";
      List.find_map
        (fun (network, evidence) ->
           if network = "*" || network = bit
           then Some ((at :: guards) @ evidence)
           else None)
        choices
;;
