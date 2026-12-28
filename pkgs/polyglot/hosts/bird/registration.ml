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
