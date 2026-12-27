open Polyglot_extracted.Observer

let rec nat = function
  | 0 -> O
  | n when n > 0 -> S (nat (n - 1))
  | _ -> invalid_arg "negative index"
;;

let rec int = function
  | O -> 0
  | S n -> 1 + int n
;;

let machine ?(blocks = [ true; false ]) rows =
  { start = O
  ; blocks
  ; rows = List.map (fun (label, edges) -> nat label, List.map nat edges) rows
  }
;;
