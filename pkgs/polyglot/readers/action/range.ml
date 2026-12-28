open Ast
module B = Polyglot_extracted.Bounds

type integer =
  { bits : int
  ; signed : bool
  }

type context =
  { typedef : string -> integer option
  ; storage : expr -> integer list
  ; accepts : string -> (integer * (int64 * int64) list) option
  ; error : string
  ; silent : string list
  }

exception Unmodeled

let int = { bits = 32; signed = true }
let long = { bits = 64; signed = true }

let range { bits; signed } =
  let size = Z.shift_left Z.one (if signed then bits - 1 else bits) in
  (if signed then Z.neg size else Z.zero), Z.pred size
;;

let within (lo, hi) n = Z.leq lo n && Z.leq n hi
let promote t = if t.bits < 32 then int else t

let common a b =
  let a = promote a
  and b = promote b in
  if a.bits <> b.bits
  then if a.bits > b.bits then a else b
  else { a with signed = a.signed && b.signed }
;;

(* an overflowing constant has no value here, although C may wrap it *)
let rec constant context e =
  let checked n t = if within (range t) n then Some (n, t) else None in
  match e with
  | Int n ->
    let n = Z.of_int64 n in
    if within (range int) n then Some (n, int) else checked n long
  | Cast (name, e) ->
    (match context.typedef name, constant context e with
     | Some t, Some (n, _) -> checked n t
     | _ -> None)
  | Binary (op, a, b) ->
    (match constant context a, constant context b with
     | Some (a, s), Some (b, t) ->
       let arithmetic f = checked (f a b) (common s t) in
       (match op with
        | Add -> arithmetic Z.add
        | Sub -> arithmetic Z.sub
        | Mul -> arithmetic Z.mul
        | Div when Z.sign b > 0 -> arithmetic Z.div
        | Shl when within (Z.zero, Z.of_int 63) b ->
          checked (Z.shift_left a (Z.to_int b)) (promote s)
        | _ -> None)
     | _ -> None)
  | _ -> None
;;

let rec exists found e =
  let within = exists found in
  found e
  ||
  match e with
  | Int _ | Slot _ | Result | Name _ -> false
  | Member (e, _) | Cast (_, e) | Not e -> within e
  | Binary (_, a, b) | Assign (a, b) -> within a || within b
  | Choice (a, b, c) -> List.exists within [ a; b; c ]
  | Call (f, args) -> List.exists within (f :: args)
  | Other args -> List.exists within args
;;

let calls =
  exists (function
    | Call _ -> true
    | _ -> false)
;;

let effects =
  exists (function
    | Call _ | Assign _ -> true
    | _ -> false)
;;

(* held maps each field that received the operand to its value and type. A store on
   only one path leaves the value unknown *)
type state =
  { context : context
  ; slot : int
  ; operand : integer
  ; held : (expr * (B.expr * integer) option) list
  }

let mentions state = exists (fun e -> e = Slot state.slot || List.mem_assoc e state.held)

(* lower a C expression and mark every conversion with the range of its type *)
let rec lower ({ context; slot; operand; held } as state) e =
  let lower = lower state in
  let convert t e = B.Within (range t, e) in
  match constant context e, e with
  | Some (n, t), _ -> B.Const n, t
  | None, Slot n when n = slot -> B.Slot, operand
  | None, e when List.mem_assoc e held ->
    (match List.assoc e held with
     | Some value -> value
     | None -> raise Unmodeled)
  | None, Cast (name, e) ->
    (match context.typedef name with
     | Some t -> convert t (fst (lower e)), t
     | None -> raise Unmodeled)
  | None, Choice (test, a, b) when not (mentions state test || effects test) ->
    let a, s = lower a
    and b, t = lower b in
    let t = common s t in
    convert t (B.Choice (a, b)), t
  | None, Binary (op, a, b) ->
    let apply e n t f =
      let e, s = lower e in
      let t = if op = Shl then promote s else common s t in
      if op <> Shl && not (within (range t) n) then raise Unmodeled;
      convert t (f (convert t e)), t
    in
    (match op, constant context a, constant context b with
     | Add, Some (n, t), None -> apply b n t (fun e -> B.Shift (n, e))
     | Mul, Some (n, t), None when Z.sign n > 0 -> apply b n t (fun e -> B.Scale (n, e))
     | Add, None, Some (n, t) -> apply a n t (fun e -> B.Shift (n, e))
     | Sub, None, Some (n, t) -> apply a n t (fun e -> B.Shift (Z.neg n, e))
     | Mul, None, Some (n, t) when Z.sign n > 0 -> apply a n t (fun e -> B.Scale (n, e))
     | Div, None, Some (n, t) when Z.sign n > 0 -> apply a n t (fun e -> B.Quot (n, e))
     | Shl, None, Some (n, t) when within (Z.zero, Z.of_int 63) n ->
       apply a n t (fun e -> B.Scale (Z.shift_left Z.one (Z.to_int n), e))
     | _ -> raise Unmodeled)
  | _ -> raise Unmodeled
;;

let rec test state e =
  let context = state.context in
  let test = test state in
  let other = function
    | Slot n -> n <> state.slot
    | _ -> false
  in
  let against op e (n, t) =
    let e, s = lower state e in
    let ((least, most) as r) = range (common s t) in
    if not (within r n) then raise Unmodeled;
    let is lo hi = B.Test (e, r, [ lo, hi ]) in
    match op with
    | Le -> is least n
    | Gt -> B.Not (is least n)
    | Ge -> is n most
    | Lt -> B.Not (is n most)
    | Eq -> is n n
    | _ -> B.Not (is n n)
  in
  let mirror = function
    | Lt -> Gt
    | Gt -> Lt
    | Le -> Ge
    | Ge -> Le
    | op -> op
  in
  match e with
  | e when not (mentions state e) -> B.Open
  | Not e -> B.Not (test e)
  | Binary (And, a, b) -> B.And (test a, test b)
  | Binary (Or, a, b) -> B.Or (test a, test b)
  | Binary (((Lt | Le | Gt | Ge | Eq | Ne) as op), a, b) ->
    (match constant context a, constant context b with
     | None, Some n -> against op a n
     | Some n, None -> against (mirror op) b n
     (* the host checks a relation between two operands *)
     | None, None when (other a || other b) && not (effects a || effects b) -> B.Open
     | _ -> raise Unmodeled)
  | e -> against Ne e (Z.zero, int)
;;

let always = B.Test (B.Const Z.zero, range int, [ Z.zero, Z.zero ])

let rec error context = function
  | Do (Call (Name name, _)) :: _ -> name = context.error
  | [ Block body ] -> error context body
  | _ -> false
;;

(* a guard adds the unknown condition of each enclosing branch *)
let rec step guard state statement =
  let { context; held; _ } = state in
  let steps guard state body =
    let state, found = List.fold_left_map (step guard) state body in
    state, List.concat found
  in
  match statement with
  | Block body -> steps guard state body
  (* a call can change or reject a field that already holds the operand *)
  | If (e, _, _) when effects e && (held <> [] || mentions state e) -> raise Unmodeled
  | If (e, body, []) when error context body ->
    state, if mentions state e then [ B.Reject (guard (test state e)) ] else []
  | If (e, _, _) when mentions state e -> raise Unmodeled
  | If (_, a, b) ->
    let guard c = guard (B.And (B.Open, c)) in
    let left, xs = steps guard state a in
    let right, ys = steps guard state b in
    let merge (target, value) =
      let known = List.assoc_opt target left.held = List.assoc_opt target right.held in
      target, if known then value else None
    in
    { state with held = List.map merge (left.held @ right.held) }, xs @ ys
  | Do (Call (Name name, _)) when name = context.error ->
    state, [ B.Reject (guard always) ]
  (* another bare name can be a macro that leaves the parser *)
  | Do (Name _) -> raise Unmodeled
  | Do (Assign (target, e)) when mentions state e ->
    if mentions state target then raise Unmodeled;
    let value, _ = lower state e in
    (match context.storage target with
     | [] -> raise Unmodeled
     | t :: _ as types ->
       let kept = Some (B.Within (range t, value), t) in
       ( { state with held = (target, kept) :: held }
       , List.map (fun t -> B.Store (range t, value)) types ))
  | Do (Call (Name name, [ e ])) when mentions state e && not (effects e) ->
    (match context.accepts name with
     | Some (parameter, accepted) ->
       let set = List.map (fun (lo, hi) -> Z.of_int64 lo, Z.of_int64 hi) accepted in
       let test = B.Test (fst (lower state e), range parameter, set) in
       state, [ B.Reject (guard (B.Not test)) ]
     | None -> raise Unmodeled)
  | Do e when mentions state e -> raise Unmodeled
  | Do (Call (Name name, args)) when List.mem name context.silent ->
    if List.exists effects args then raise Unmodeled;
    state, []
  | Do e ->
    (* two bases can name the same object, so compare fields by name *)
    let alias target e =
      match target, e with
      | Member (_, a), Member (_, b) -> a = b
      | _ -> target = e
    in
    let replaced = function
      | Assign (target, _) ->
        List.exists (fun (field, _) -> exists (alias target) field) held
      | _ -> false
    in
    if held <> [] && (calls e || exists replaced e) then raise Unmodeled;
    state, []
;;

let derive context ~slot ~operand statements =
  let state = { context; slot; operand; held = [] } in
  match List.fold_left_map (step Fun.id) state statements with
  | exception Unmodeled -> None
  | _, steps ->
    B.bounds [ range operand ] (List.concat steps)
    |> List.map (fun (lo, hi) -> Z.to_int64 lo, Z.to_int64 hi)
    |> Option.some
;;
