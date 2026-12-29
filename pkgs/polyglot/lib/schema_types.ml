type origin =
  { path : string
  ; line : int
  ; last : int
  ; column : int option
  }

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
  | Or_symbol of kind (** a value or the name of a constant *)
  | Boolean of
      { yes : string
      ; no : string
      }
  | Integer of (int64 * int64) list
  | Quoted of
      { min_length : int
      ; max_length : int
      ; forbid : string
      }
  | Enum of string list
  | Word
  | Lexeme of string
  | Escaped of string option
  | Text of string (** any text, in quotes with escapes unless this pattern matches it *)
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
      ; text : bool (** an entry can be native text *)
      ; min : int
      ; max : int option
      ; additive : bool (** the host adds the entries of a second statement *)
      }
  | Block of string

type token =
  | Fixed of string
  | Pattern of string
  | Choices of string list

(* the types that the host states for the children of a production, or for a method that a
   token names, whose receiver comes first. None means that it states no fixed type *)
type signature =
  { symbol : string
  ; tag : string
  ; args : string option list
  ; result : string option
  ; origin : origin
  }

(* the terminal or rule whose spelling the document supplies. Fixed tokens have none *)
type lexeme =
  { spelling : string
  ; symbol : string option
  }

type production =
  { tag : string
  ; symbols : string list
  ; origin : origin
  }

(* patterns for the lexemes whose characters have no structure, and for what native text
   cannot contain. With [word], lines end statements, white space separates words and only a
   word can be a brace. The host then acts on [stop] before it reads any lexeme. With
   [terminator] as well, only that text or a block ends a statement *)
type text =
  { string : string
  ; comment : string
  ; stop : string
  ; word : string option
  ; terminator : string option
  }

type grammar =
  { tokens : (string * token) list
  ; rules : (string * production list) list
  ; signatures : signature list
  ; text : text option
  }

type piece =
  | Literal of string
  | Argument of string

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
  ; resolve : string option
    (** a scope whose effective settings follow from its forms, because they include every
        write to the fields that [assigns] names *)
  ; scopes : scope list
  ; excluded : exclusion list
  }
