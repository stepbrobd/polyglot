type origin =
  { path : string
  ; line : int
  ; last : int
  ; column : int option
  }

type finish =
  | Return
  | Decision

type family =
  | V4
  | V6
  | Both

type prefix =
  | Full
  | Compact

type kind =
  | Optional_arg of
      { prefix : string
      ; suffix : string
      ; item : kind
      }
  | Or_token of
      { item : kind
      ; tokens : string list
      }
  | Boolean of
      { yes : string
      ; no : string
      }
  | Integer of (int64 * int64) list
  | Integer_expr of (int64 * int64) list
  | Quoted of
      { min_length : int
      ; max_length : int
      ; forbid : string
      }
  | Enum of string list
  | Word
  | Lexeme of string
  | Escaped of string option
  | Braced
  | Identifier of
      { max_length : int option
      ; except : string option
      }
  | Symbol of string list
  | Ip of
      { family : family
      ; prefix : prefix option
      ; zone : bool
      }
  | Syntax of string
  | Variant of string
  | Series of
      { scope : string
      ; separator : string
      ; terminator : string
      }
  | Block of string
  | Parameters
  | Locals
  | Commands of finish

type token =
  | Fixed of string
  | Pattern of string
  | Choices of string list

(* fixed tokens carry no terminal *)
type lexeme =
  { spelling : string
  ; terminal : string option
  }

type production =
  { tag : string
  ; symbols : string list
  ; origin : origin
  }

type grammar =
  { tokens : (string * token) list
  ; rules : (string * production list) list
  }

type piece =
  | Literal of string
  | Argument of string

type operator =
  { emit : piece list
  ; nonzero : bool
  }

type attribute =
  { optional : bool
  ; writable : bool
  }

(* straight-line programs with a single bounded integer type *)
type program =
  { scalar : string
  ; minimum : int64
  ; maximum : int64
  ; operators : (string * operator) list
  ; attributes : (string * attribute) list
  ; parameter : piece list
  ; parameter_sep : string
  ; local : piece list
  ; assign : piece list
  ; return_value : piece list
  ; exits : (string * string) list
  ; call : piece list
  ; call_sep : string
  ; statement_sep : string
  }

type cardinality =
  | Optional
  | Many

type relation =
  | Direct
  | Enclosing

type doc =
  { text : string
  ; origin : origin
  ; anchor : string
  ; relation : relation
  }

type form =
  { name : string
  ; args : (string * kind) list
  ; identity : string option
  ; assigns : string option
  ; cardinality : cardinality
  ; emit : piece list
  ; origins : origin list
  ; docs : doc option
  ; review : string option
  }

type scope =
  { id : string
  ; forms : form list
  }

type exclusion =
  { scope : string
  ; name : string
  ; reason : string
  ; count : int
  ; origin : origin
  }

type identifier =
  { pattern : string
  ; quote : string option
  }

type candidate =
  { language : string
  ; version : string
  ; compiler : string
  ; url : string option
  ; files : (string * string) list
  ; root : string
  ; identifier : identifier option
  ; grammar : grammar option
  ; program : program option
  ; resolve : string option
    (** a scope whose effective settings follow from its forms, because they include every
        write to the fields that [assigns] names *)
  ; scopes : scope list
  ; excluded : exclusion list
  }
