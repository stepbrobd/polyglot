type rule =
  { pattern : string
  ; action : string
  ; origin : Polyglot.Schema.origin
  }

type t =
  { text : string
  ; active : string
  ; rules : rule list
  }

(** Read rules with whitespace-free patterns and single-line or braced C actions.
    Preserve the layout of the file when hiding comments. *)
val read : path:string -> string -> t
