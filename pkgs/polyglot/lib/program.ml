open Schema
module Flow = Polyglot_extracted.Flow

type place =
  | Local of string
  | Attribute of string

type expression =
  | Number of int64
  | Read of place
  | Binary of string * expression * expression
  | Call of string * expression list

type command =
  | Assign of place * expression
  | Return_value of expression
  | Exit of string

type t =
  { parameters : string list
  ; locals : string list
  ; commands : command list
  }

(* calls are opaque, and may perform additional reads and writes *)
type access =
  | Load of place
  | Invoke of string
  | Check_nonzero of string

let accesses spec command =
  let rec visit expr rest =
    match expr with
    | Number _ -> rest
    | Read place -> Load place :: rest
    | Call (name, args) -> List.fold_right visit args (Invoke name :: rest)
    | Binary (op, left, right) ->
      let rest =
        match right with
        | Number _ -> rest
        | _ when (List.assoc op spec.operators).nonzero -> Check_nonzero op :: rest
        | _ -> rest
      in
      visit left (visit right rest)
  in
  match command with
  | Assign (_, expr) | Return_value expr -> visit expr []
  | Exit _ -> []
;;

let step spec cmd =
  let local = function
    | Load (Local x) -> Some x
    | _ -> None
  in
  let reads = List.filter_map local (accesses spec cmd) in
  match cmd with
  | Assign (Local dst, _) -> Flow.Assign (dst, reads)
  | Assign (Attribute _, _) -> Flow.Perform reads
  | Return_value _ | Exit _ -> Flow.Stop reads
;;

let defaults : (string * kind) list -> Json.fields =
  List.filter_map (function
    | key, Parameters -> Some (key, `List [])
    | key, Locals -> Some (key, `Assoc [])
    | _ -> None)
;;

let parse spec at descriptors read =
  let identifier at value =
    let s = Json.string at value in
    if not (Schema.identifier ~max_length:spec.max_length s)
    then Json.mismatch at "an identifier" value;
    s
  in
  let place ~write at = function
    | `Assoc [ ("attribute", v) ] ->
      let key = Json.string at v in
      (match List.assoc_opt key spec.attributes with
       | Some attr when write && not attr.writable ->
         Source.fail "%s cannot write %S" at key
       | Some _ -> Attribute key
       | None -> Source.fail "%s has unknown attribute %S" at key)
    | v -> Local (identifier at v)
  in
  let rec expression at = function
    | (`Int _ | `Intlit _) as value ->
      let n = Json.int64 at value in
      if n < spec.minimum || n > spec.maximum
      then Source.fail "%s literal %Ld outside [%Ld,%Ld]" at n spec.minimum spec.maximum;
      Number n
    | (`String _ | `Assoc [ ("attribute", _) ]) as v -> Read (place ~write:false at v)
    | `Assoc [ ("call", v) ] ->
      let get = Json.record at [ "name"; "args" ] v in
      let name = identifier at (get "name") in
      let arg i = expression (Printf.sprintf "%s.%s[%d]" at name i) in
      Call (name, List.mapi arg (Json.list at (get "args")))
    | `Assoc [ (op, `List [ left; right ]) ] ->
      let operator =
        match List.assoc_opt op spec.operators with
        | Some op -> op
        | None -> Source.fail "%s has unknown operator %S" at op
      in
      let at = at ^ "." ^ op in
      let left = expression (at ^ "[0]") left in
      let right = expression (at ^ "[1]") right in
      if operator.nonzero && right = Number 0L then Source.fail "%s has a zero divisor" at;
      Binary (op, left, right)
    | v -> Json.mismatch at "a number, local, attribute, call or binary expression" v
  in
  let command finish path i v =
    let at = Printf.sprintf "%s[%d]" path i in
    match v with
    | `Assoc [ ("assign", `List [ target; value ]) ] ->
      Assign (place ~write:true at target, expression at value)
    | `Assoc [ ("return", expr) ] when finish = Return ->
      Return_value (expression at expr)
    | `String key when finish = Decision && List.mem_assoc key spec.exits -> Exit key
    | _ ->
      Json.mismatch
        at
        (match finish with
         | Return -> "an assignment or return"
         | Decision -> "an assignment or decision")
        v
  in
  let binding at key ty =
    let name = identifier at key in
    if List.mem_assoc name spec.attributes
    then Source.fail "%s shadows attribute %S" at name;
    if Json.string at ty <> spec.scalar then Json.mismatch at spec.scalar ty;
    name
  in
  let field kind parse =
    match List.find_opt (fun (_, k) -> k = kind) descriptors with
    | None -> []
    | Some (key, _) -> parse (at ^ "." ^ key) (read key)
  in
  let parameters =
    field Parameters (fun at v ->
      let parameter v =
        let get = Json.record at [ "name"; "type" ] v in
        binding at (get "name") (get "type")
      in
      List.map parameter (Json.list at v))
  in
  let locals =
    field Locals (fun at v ->
      Json.fields at v
      |> List.map (fun (key, ty) -> binding at (`String key) ty)
      |> List.sort String.compare)
  in
  let declared = parameters @ locals in
  if List.length (List.sort_uniq String.compare declared) <> List.length declared
  then Source.fail "%s repeats a parameter or local" at;
  let key, finish =
    match
      List.find_map
        (function
          | key, Commands finish -> Some (key, finish)
          | _ -> None)
        descriptors
    with
    | Some pair -> pair
    | None -> Source.fail "%s has no commands" at
  in
  let path = at ^ "." ^ key in
  let commands = List.mapi (command finish path) (Json.list path (read key)) in
  if not (Flow.check String.equal declared parameters (List.map (step spec) commands))
  then
    Source.fail
      "%s requires declared destinations, initialized locals and one final exit"
      path;
  { parameters; locals; commands }
;;
