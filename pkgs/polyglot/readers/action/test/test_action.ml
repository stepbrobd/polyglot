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
typedef unsigned char level;
#define level unsigned int
struct small { unsigned char hold; };
typedef struct small peer;
struct peer {
  unsigned hold, retry;
  u16 port; /* listening */
  struct queue { int length; } queue;
  struct peer *next;
  level level;
  char *name;
  u16 flags : 3, mode : 2;
#ifdef DEBUG
  int trace;
#endif
};
#endif|}
;;

(* the conditional is not an include guard *)
let platform =
  {|#pragma once
#ifndef FAST
typedef unsigned char speed;
#endif|}
;;

let declarations =
  let load = function
    | "peer.h" -> Some header
    | "platform.h" -> Some platform
    | _ -> None
  in
  let prologue =
    {|%{
#include "peer.h"
#include "platform.h"
#define PEER ((struct peer *) this)
static struct peer *current;
%}|}
  in
  Declarations.read ~undefined:[] ~load [ "parse.y", prologue ]
;;

let context =
  Range.
    { typedef = (fun name -> Option.map fst (Declarations.integer declarations name))
    ; storage =
        (fun e -> Declarations.storage declarations e |> Option.map fst |> Option.to_list)
    ; accepts =
        (fun name ->
          if name = "check_u16"
          then Some ({ bits = 32; signed = false }, [ 0L, 65535L ])
          else None)
    ; error = "error"
    ; silent = [ "warn" ]
    }
;;

let uint = Range.{ bits = 32; signed = false }
let most = 4294967295L
let derive = Range.derive context ~slot:1 ~operand:uint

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
  ; [ 0L, 65535L ], "PEER->port = $2 ? $1 : 0;"
  ; [ 0L, 65535L ], "if ($2) PEER->port = $1;"
  ; ( [ 0L, 9L ]
    , {|/* if ($1 > 3) error(); */ log("if ($1 > 4) error();"); if ($1 > 9) error();|} )
    (* a value whose check wraps is not admitted *)
  ; [ 0L, 0L ], "PEER->hold = $1; if ($1 * 65536 > 9) error();"
  ; [ 0L, 0L; 2L, 65535L ], "PEER->hold = $1; if ($1 * 65536 == 65536) error();"
    (* later statements can read the stored field *)
  ; [ 0L, 9L ], "PEER->port = $1; if (PEER->port > 9) error();"
  ; [ 0L, 127L ], "PEER->port = $1; ((peer *) this)->hold = PEER->port * 2;"
  ; [ 0L, most ], {|PEER->hold = $1; warn("deprecated"); current->port = 1;|}
  ; [], "PEER->hold = $1; error();"
    (* the type of a literal depends on its base and suffix *)
  ; [ 2147483648L, most ], "PEER->queue.length = $1 - 0x80000000;"
  ; [ 0L, most ], "PEER->queue.length = $1 - 2147483648;"
  ; [ 0L, 8L ], "PEER->hold = $1; if ($1 > 010ULL) error();"
  ; [ 0L, 255L ], "((peer *) this)->hold = $1;"
  ; [ 0L, most ], "// ignored \\\nerror();\nPEER->hold = $1;"
    (* the parser cannot decide conditions on other values *)
  ; [ 0L, most ], "PEER->hold = $1; if ($1 > $2) error();"
  ; [ 0L, most ], "PEER->hold = $1; if ($1 > 9 && current->port) error();"
  ; [ 0L, most ], "if (current->port) { if ($1 > 9) error(); } PEER->hold = $1;"
  ]
;;

let unmodeled =
  [ "PEER->hold = $1 & 0xff;"
  ; "PEER->port = PEER->hold = $1 << 1;"
  ; "PEER->hold = $1; PEER->hold = 0;"
  ; "PEER->hold = $1; current->hold = 0;"
  ; "$1 = 0; PEER->hold = $1;"
  ; "PEER->hold = $1; adjust($1);"
  ; "PEER->hold = $1; adjust(this);"
  ; "PEER->hold = $1; if (adjust(this)) error();"
  ; "PEER->hold = $1; PEER->retry = adjust(this);"
  ; "PEER->hold = $1; if ($1 > ($2 = 3)) error();"
  ; "if ($2) PEER->port = $1; PEER->hold = PEER->port;"
  ; "PEER->hold = $1; if ($1 > maximum) error();"
  ; "PEER->hold = $1 * 2L;"
  ; "PEER->level = $1;"
  ; "PEER->hold = (speed) $1;"
  ; "next->hold = $1;"
  ; "PEER->hold = $1 * MODE;"
  ; "PEER->mode = $1;"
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
let rec evaluate ?(first = true) x =
  let evaluate = evaluate ~first in
  let common (s : Range.integer) (t : Range.integer) =
    if s.bits > t.bits
    then s
    else if t.bits > s.bits
    then t
    else { s with signed = s.signed && t.signed }
  in
  let promote (t : Range.integer) =
    if t.bits < 32 then Range.{ bits = 32; signed = true } else t
  in
  function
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
    let s = promote s
    and t = promote t in
    let kind = if op = Shl then s else common s t in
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
  | Choice (_, a, b) ->
    let a, s, p = evaluate x a
    and b, t, q = evaluate x b in
    let n, exact = if first then a, p else b, q in
    convert (common (promote s) (promote t)) (n, exact)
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
    (pair
       (oneof_list [ "hold"; "port" ])
       (let e = value 3 in
        oneof
          [ e
          ; map2 (fun a b -> Choice (Slot 2, a, b)) e e
          ; map2 (fun a b -> Choice (Slot 2, a, b)) e literal
          ]))
    (guard 2)
    (list_size (return 24) operand)
;;

(* an admitted operand is stored exactly and passes a check of exact values. any other
   operand fails one of these *)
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
              let stored first =
                let n, _, exact = evaluate ~first x value in
                let _, _, exact = convert (List.hd (context.storage target)) (n, exact) in
                exact
              in
              let rejected, exact = holds x guard in
              admitted = (stored true && stored false && exact && not rejected))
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
