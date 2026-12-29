open Polyglot

(* a function that reads the arguments of a directive *)
type t =
  { name : string
  ; body : string
  ; at : Schema.origin
  }

let head =
  Re.Perl.compile_pat
    {|\n([a-z0-9_]+)\(ngx_conf_t \*cf, ngx_command_t \*cmd,[ \n\t]+void \*[a-z]+\)\n\{\n|}
;;

let finish = Re.compile (Re.str "\n}\n")

let all ~path ~span text =
  Re.all head text
  |> List.map (fun m ->
    let first, _ = Re.Group.offset m 1 in
    let start = Re.Group.stop m 0 in
    match Re.exec_opt ~pos:(start - 1) finish text with
    | None -> Source.fail "Unfinished function in %s" path
    | Some stop ->
      let last = Re.Group.start stop 0 in
      { name = Re.Group.get m 1
      ; body = String.sub text start (Int.max 0 (last - start))
      ; at = span (first, last + 2)
      })
;;

let includes affix f = String.includes ~affix f.body

(* The statement that refuses a second directive tests a field that the first one sets, and
   every path through it leaves the function. A test for equality looks for one value of the
   field, such as off, and accepts others. No path before it can accept the directive *)
let guards f =
  let rec header text = function
    | line :: rest ->
      let text = text ^ line in
      if String.ends_with ~suffix:"{" line then text, rest else header text rest
    | [] -> text, []
  in
  let rec block lines = function
    | "    }" :: rest -> Some (List.rev lines, rest)
    | line :: rest when line = "" || String.starts_with ~prefix:"        " line ->
      block (if String.trim line = "" then lines else line :: lines) rest
    | _ -> None
  in
  let refuses line =
    List.mem (String.trim line) [ {|return "is duplicate";|}; {|return "duplicate";|} ]
  in
  let accepts test line =
    let line = String.trim line in
    String.starts_with ~prefix:"return " line
    && (not (String.starts_with ~prefix:"return \"" line))
    && line <> "return NGX_CONF_ERROR;"
    && not (String.includes ~affix:"!= NGX_CONF_OK" test)
  in
  let rec scan = function
    (* the branch for another system can accept every use *)
    | "#if (NGX_WIN32)" :: rest ->
      scan (List.drop_while (fun line -> not (List.mem line [ "#else"; "#endif" ])) rest)
    | line :: _ when accepts "" line -> false
    | line :: _ as lines when String.starts_with ~prefix:"    if (" line ->
      let test, rest = header "" lines in
      (match block [] rest with
       | None -> scan rest
       | Some (body, rest) ->
         let leaves =
           match List.rev body with
           | last :: _ -> String.starts_with ~prefix:"        return " last
           | [] -> false
         in
         (leaves && List.exists refuses body && not (String.includes ~affix:"==" test))
         || ((not (List.exists (accepts test) body)) && scan rest))
    | _ :: rest -> scan rest
    | [] -> false
  in
  scan (String.split_on_char '\n' f.body)
;;

let delegate =
  Re.Perl.compile_pat
    {|\n    [a-z]+ = ([a-z0-9_]+)\(cf, cmd, conf\);\n\s*if \([a-z]+ != NGX_CONF_OK\) \{\n        return [a-z]+;|}
;;

(* whether a second directive in one block is an error *)
let rec once find f =
  guards f
  ||
  match Re.exec_opt delegate ("\n" ^ f.body) with
  | Some m -> Option.fold ~none:false ~some:(once find) (find (Re.Group.get m 1))
  | None -> false
;;

(* Whether every argument has the same meaning and the setter adds each of them to an array
   or a set. A second directive then adds its own. Named parameters belong to one directive *)
let uniform =
  let loop = Re.Perl.compile_pat {|for \(i = 1; i < (cf->args->)?nelts; i\+\+\)|} in
  let named = Re.Perl.compile_pat {|ngx_strncmp\([^"]*"[a-z_]+[=:]"|} in
  let adds = Re.Perl.compile_pat {|ngx_array_push\(|\|=|_add_[a-z_]+\(|} in
  fun f -> Re.execp loop f.body && Re.execp adds f.body && not (Re.execp named f.body)
;;

let obsolete = includes "directive is obsolete"
