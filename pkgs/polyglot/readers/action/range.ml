open Ast
module B = Polyglot_extracted.Bounds

type integer =
  { bits : int
  ; signed : bool
  }

type context =
  { typedef : string -> integer option
  ; storage : expr -> integer option
  ; accepts : string -> int64 option
  ; error : string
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

let rec mentions slot = function
  | Slot n -> n = slot
  | Int _ | Result | Name _ -> false
  | Member (e, _) | Cast (_, e) | Not e -> mentions slot e
  | Binary (_, a, b) | Assign (a, b) -> mentions slot a || mentions slot b
  | Choice (a, b, c) -> List.exists (mentions slot) [ a; b; c ]
  | Call (f, args) -> List.exists (mentions slot) (f :: args)
  | Other args -> List.exists (mentions slot) args
;;

(* lower a C expression and mark every conversion with the range of its type *)
let rec lower context slot operand e =
  let lower = lower context slot operand in
  let convert t e = B.Within (range t, e) in
  match constant context e, e with
  | Some (n, t), _ -> B.Const n, t
  | None, Slot n when n = slot -> B.Slot, operand
  | None, Cast (name, e) ->
    (match context.typedef name with
     | Some t -> convert t (fst (lower e)), t
     | None -> raise Unmodeled)
  | None, Choice (test, a, b) when not (mentions slot test) ->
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

let other slot = function
  | Slot n -> n <> slot
  | _ -> false
;;

let rec test context slot operand e =
  let test = test context slot operand in
  let against op e (n, t) =
    let e, s = lower context slot operand e in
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
  | e when not (mentions slot e) -> B.Open
  | Not e -> B.Not (test e)
  | Binary (And, a, b) -> B.And (test a, test b)
  | Binary (Or, a, b) -> B.Or (test a, test b)
  | Binary (((Lt | Le | Gt | Ge | Eq | Ne) as op), a, b) ->
    (match constant context a, constant context b with
     | None, Some n -> against op a n
     | Some n, None -> against (mirror op) b n
     (* the host checks a relation between two operands *)
     | None, None when other slot a || other slot b -> B.Open
     | _ -> raise Unmodeled)
  | e -> against Ne e (Z.zero, int)
;;

let rec writes statements =
  let rec expression = function
    | Assign (target, e) -> target :: expression e
    | Int _ | Slot _ | Result | Name _ -> []
    | Member (e, _) | Cast (_, e) | Not e -> expression e
    | Binary (_, a, b) -> expression a @ expression b
    | Choice (a, b, c) -> List.concat_map expression [ a; b; c ]
    | Call (f, args) -> List.concat_map expression (f :: args)
    | Other args -> List.concat_map expression args
  in
  List.concat_map
    (function
      | Do e -> expression e
      | If (e, a, b) -> expression e @ writes a @ writes b
      | Block body -> writes body)
    statements
;;

let steps context slot operand statements =
  let targets = writes statements in
  (* a chained assignment passes the converted value to the next target *)
  let rec store target e =
    if mentions slot target || List.length (List.filter (( = ) target) targets) <> 1
    then raise Unmodeled;
    match context.storage target, e with
    | None, _ -> raise Unmodeled
    | Some t, Assign (inner, e) ->
      let steps, value = store inner e in
      let value = B.Within (range t, value) in
      B.Store (range t, value) :: steps, value
    | Some t, e ->
      let value = B.Within (range t, fst (lower context slot operand e)) in
      [ B.Store (range t, value) ], value
  in
  let rec error = function
    | [ Do (Call (Name name, _)) ] -> name = context.error
    | [ Block body ] -> error body
    | _ -> false
  in
  (* a check in a branch rejects a value only when the branch is taken *)
  let rec statement guard = function
    | Block body -> List.concat_map (statement guard) body
    | If (e, body, []) when error body ->
      if mentions slot e then [ B.Reject (guard (test context slot operand e)) ] else []
    | If (e, a, b) ->
      if mentions slot e then raise Unmodeled;
      let guard c = guard (B.And (B.Open, c)) in
      List.concat_map (statement guard) (a @ b)
    (* a bare name can be a macro that leaves the parser *)
    | Do (Name _) -> raise Unmodeled
    | Do e when not (mentions slot e) -> []
    | Do (Assign (target, e)) -> fst (store target e)
    | Do (Call (Name name, [ e ])) ->
      (match context.accepts name with
       | Some most ->
         [ B.Reject (guard (test context slot operand (Binary (Gt, e, Int most)))) ]
       | None -> raise Unmodeled)
    | Do _ -> raise Unmodeled
  in
  List.concat_map (statement Fun.id) statements
;;

let derive context ~slot ~operand ~universe:(lo, hi) statements =
  match steps context slot operand statements with
  | exception Unmodeled -> None
  | steps ->
    B.bounds [ Z.of_int64 lo, Z.of_int64 hi ] (B.Store (range operand, B.Slot) :: steps)
    |> List.map (fun (lo, hi) -> Z.to_int64 lo, Z.to_int64 hi)
    |> Option.some
;;
