open Polyglot_action
open Ast

let header =
  {|#ifndef PEER_H
#define PEER_H
typedef unsigned int uint;
typedef unsigned short u16;
#define LIMIT (1 << 8)
#define MODE 1
#ifdef DEBUG
#undef MODE
#define MODE 2
typedef unsigned char narrow;
#endif
struct peer {
  unsigned hold, retry;
  u16 port; /* listening */
  struct queue { int length; } queue;
  char *name;
#ifdef DEBUG
  int trace;
#endif
};
#endif|}
;;

let declarations =
  let load = function
    | "peer.h" -> Some header
    | _ -> None
  in
  let prologue =
    {|#include "peer.h"
#define PEER ((struct peer *) this)
static struct peer *current;|}
  in
  Declarations.read ~undefined:[] ~load [ "parse.y", prologue ]
;;

let context =
  Range.
    { typedef = (fun name -> Option.map fst (Declarations.integer declarations name))
    ; storage = (fun e -> Option.map fst (Declarations.storage declarations e))
    ; accepts = (fun name -> if name = "check_u16" then Some 65535L else None)
    ; error = "error"
    }
;;

let uint = Range.{ bits = 32; signed = false }
let most = 4294967295L
let derive = Range.derive context ~slot:1 ~operand:uint ~universe:(0L, most)

let ranges text =
  let macro name = Option.map fst (Declarations.macro declarations name) in
  Option.bind
    (Lexer.parse ~macro ~is_type:(Declarations.is_type declarations) text)
    derive
;;

let expect expected text () =
  Alcotest.(check (option (list (pair int64 int64)))) text expected (ranges text)
;;

let modeled =
  [ [ 0L, most ], "PEER->hold = $1;"
  ; [ 0L, 65535L ], "current->port = $1;"
  ; [ 0L, 2147483647L ], "PEER->queue.length = $1;"
  ; [ 0L, 255L ], {|if ($1 >= LIMIT) error("limit", $1); PEER->hold = $1;|}
  ; [ 0L, 255L ], "PEER->hold = $1; if (!($1 <= 0xff)) { error(); }"
  ; [ 0L, 0L; 3L, 65535L ], "PEER->port = $1; if ($1 && $1 < 3) error();"
  ; [ 0L, 65535L ], "check_u16($1); PEER->hold = $1;"
  ; [ 0L, 71582788L ], "PEER->hold = $1 * 60;"
  ; [ 0L, 32767L ], "PEER->port = PEER->hold = $1 << 1;"
  ; [ 0L, 65535L ], "PEER->port = $2 ? $1 : 0;"
  ; [ 0L, 65535L ], "if ($2) PEER->port = $1;"
  ; ( [ 0L, 9L ]
    , {|/* if ($1 > 3) error(); */ log("if ($1 > 4) error();"); if ($1 > 9) error();|} )
    (* the parser cannot decide conditions on other values *)
  ; [ 0L, most ], "PEER->hold = $1; if ($1 > $2) error();"
  ; [ 0L, most ], "PEER->hold = $1; if ($1 > 9 && current->port) error();"
  ; [ 0L, most ], "if (current->port) { if ($1 > 9) error(); } PEER->hold = $1;"
  ]
;;

let unmodeled =
  [ "PEER->hold = $1 & 0xff;"
  ; "PEER->hold = $1; PEER->hold = 0;"
  ; "$1 = 0; PEER->hold = $1;"
  ; "PEER->hold = $1; adjust($1);"
  ; "PEER->hold = $1; if ($1 > maximum) error();"
  ; "PEER->hold = $1 * MODE;"
  ; "PEER->hold = sizeof(u16) * $1;"
  ; "PEER->trace = $1;"
  ; "PEER->name = $1;"
  ; "PEER->hold = (narrow) $1;"
  ; "if (current) return; PEER->hold = $1;"
  ; "if (current) YYABORT; PEER->hold = $1;"
  ; "for (;;) PEER->hold = $1;"
  ; "PEER->hold += $1;"
  ; "if ($1 >= (1 << 31)) error();"
  ; "if (($1 > 9) == 0) error();"
  ]
;;

(* evaluate with C conversions and record whether any of them changed a value *)
let rec evaluate x = function
  | Slot _ -> x, uint, true
  | Int n ->
    let n = Z.of_int64 n in
    n, Range.{ bits = (if Z.numbits n < 32 then 32 else 64); signed = true }, true
  | Cast (name, e) ->
    let n, _, exact = evaluate x e in
    convert (Option.get (context.typedef name)) (n, exact)
  | Binary (op, a, b) ->
    let a, s, p = evaluate x a
    and b, t, q = evaluate x b in
    let promote (t : Range.integer) =
      if t.bits < 32 then Range.{ bits = 32; signed = true } else t
    in
    let s = promote s
    and t = promote t in
    let kind =
      if op = Shl || s.bits > t.bits
      then s
      else if t.bits > s.bits
      then t
      else { s with signed = s.signed && t.signed }
    in
    let a, _, p = convert kind (a, p) in
    let b, _, q = if op = Shl then b, t, q else convert kind (b, q) in
    let result =
      match op with
      | Add -> Z.add a b
      | Sub -> Z.sub a b
      | Mul -> Z.mul a b
      | Div -> Z.div a b
      | Shl -> Z.shift_left a (Z.to_int b)
      | _ -> if compare_with op a b then Z.one else Z.zero
    in
    convert kind (result, p && q)
  | _ -> assert false

and compare_with op a b =
  let order = Z.compare a b in
  match op with
  | Lt -> order < 0
  | Le -> order <= 0
  | Gt -> order > 0
  | Ge -> order >= 0
  | Eq -> order = 0
  | _ -> order <> 0

and convert (kind : Range.integer) (n, exact) =
  let wrapped =
    if kind.signed then Z.signed_extract n 0 kind.bits else Z.extract n 0 kind.bits
  in
  wrapped, kind, exact && Z.equal wrapped n
;;

let rec holds x = function
  | Not e ->
    let value, exact = holds x e in
    not value, exact
  | Binary (((And | Or) as op), a, b) ->
    let a, p = holds x a
    and b, q = holds x b in
    (if op = And then a && b else a || b), p && q
  | e ->
    let n, _, exact = evaluate x e in
    not (Z.equal n Z.zero), exact
;;

let generate =
  let open QCheck2.Gen in
  let literal =
    map
      (fun n -> Int n)
      (oneof_list [ 0L; 1L; 2L; 3L; 60L; 255L; 65536L; 2147483647L; most ])
  in
  let positive = map (fun n -> Int n) (oneof_list [ 1L; 2L; 60L; 1000L; 65536L ]) in
  let rec value depth =
    if depth = 0
    then return (Slot 1)
    else (
      let e = value (depth - 1) in
      oneof
        [ e
        ; map2 (fun a b -> Binary (Add, a, b)) e literal
        ; map2 (fun a b -> Binary (Add, a, b)) literal e
        ; map2 (fun a b -> Binary (Sub, a, b)) e literal
        ; map2 (fun a b -> Binary (Mul, a, b)) e positive
        ; map2 (fun a b -> Binary (Div, a, b)) e positive
        ; map2 (fun e n -> Binary (Shl, e, Int (Int64.of_int n))) e (int_range 0 9)
        ; map2 (fun t e -> Cast (t, e)) (oneof_list [ "u16"; "uint"; "int"; "int64_t" ]) e
        ])
  in
  let comparison =
    let* op = oneof_list [ Lt; Le; Gt; Ge; Eq; Ne ] in
    let* e = value 1 in
    let* n = literal in
    oneof_list [ Binary (op, e, n); Binary (op, n, e) ]
  in
  let rec guard depth =
    if depth = 0
    then comparison
    else (
      let c = guard (depth - 1) in
      oneof
        [ c
        ; map (fun c -> Not c) c
        ; map2 (fun a b -> Binary (And, a, b)) c c
        ; map2 (fun a b -> Binary (Or, a, b)) c c
        ])
  in
  let near n = map (fun d -> Int64.add n (Int64.of_int d)) (int_range (-2) 2) in
  let operand =
    oneof
      [ map Int64.of_int (int_range 0 (Int64.to_int most))
      ; bind (oneof_list [ 0L; 60L; 255L; 65535L; 71582788L; 2147483647L; most ]) near
      ]
    |> map (fun n -> Int64.max 0L (Int64.min most n))
  in
  triple
    (pair (oneof_list [ "hold"; "port" ]) (value 2))
    (guard 2)
    (list_size (return 24) operand)
;;

(* an admitted operand is stored exactly. any other operand is changed or rejected *)
let agrees =
  QCheck2.Test.make
    ~name:"derived ranges agree with C evaluation"
    ~count:5000
    generate
    (fun ((field, value), guard, operands) ->
       let target = Member (Cast ("struct peer *", Name "this"), field) in
       let action =
         [ Do (Assign (target, value)); If (guard, [ Do (Call (Name "error", [])) ], []) ]
       in
       match derive action with
       | None -> QCheck2.assume_fail ()
       | Some ranges ->
         List.for_all
           (fun n ->
              let x = Z.of_int64 n in
              let admitted = List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges in
              let stored =
                let n, _, exact = evaluate x value in
                let _, _, exact =
                  convert (Option.get (context.storage target)) (n, exact)
                in
                exact
              in
              let rejected, certain = holds x guard in
              if admitted
              then stored && not (rejected && certain)
              else (not stored) || rejected)
           operands)
;;

let () =
  let cases expected =
    List.map (fun text -> Alcotest.test_case text `Quick (expect expected text))
  in
  Alcotest.run
    "action"
    [ ( "modeled"
      , List.concat_map (fun (ranges, text) -> cases (Some ranges) [ text ]) modeled )
    ; "unmodeled", cases None unmodeled
    ; "evaluation", [ QCheck_alcotest.to_alcotest agrees ]
    ]
;;
