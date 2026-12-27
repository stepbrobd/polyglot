exception Error of string

let fail fmt = Printf.ksprintf (fun message -> raise (Error message)) fmt

let protect f =
  try Ok (f ()) with
  | Error message | Sys_error message | Yojson.Json_error message -> Result.Error message
;;

module Paths = Map.Make (String)

type t =
  { root : string
  ; mutable files : string Paths.t
  }

let create root = { root; files = Paths.empty }
let files t = Paths.bindings t.files
let digest text = Digestif.SHA256.(to_hex (digest_string text))

let check_path path =
  if
    (not (String.is_valid_utf_8 path))
    || String.split_on_char '/' path
       |> List.exists (function
         | "" | "." | ".." -> true
         | part -> String.contains part '\000')
  then fail "expected a relative source path, got %S" path
;;

let read t path =
  check_path path;
  let text =
    In_channel.with_open_bin (Filename.concat t.root path) In_channel.input_all
  in
  let hash = digest text in
  (match Paths.find_opt path t.files with
   | Some previous when previous <> hash -> fail "%s changed during extraction" path
   | _ -> t.files <- Paths.add path hash t.files);
  text
;;
