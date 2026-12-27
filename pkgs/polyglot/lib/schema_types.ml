type origin =
  { path : string
  ; line : int
  ; last : int
  ; column : int option
  }

type kind =
  | Boolean of
      { yes : string
      ; no : string
      }
  | Integer of (int64 * int64) list
  | Enum of string list
  | Word
  | Identifier of { max_length : int }
  | Ipv4
  | Block of string

type piece =
  | Literal of string
  | Argument of string

type cardinality =
  | Optional
  | Many

type view =
  | Named
  | Ordered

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
  ; cardinality : cardinality
  ; emit : piece list
  ; origins : origin list
  ; docs : doc option
  ; review : string option
  }

type scope =
  { id : string
  ; view : view
  ; forms : form list
  }

type exclusion =
  { scope : string
  ; name : string
  ; reason : string
  ; count : int
  ; origin : origin
  }

type build =
  { compiler : string
  ; recipe : int
  ; source_url : string option
  ; profile : string option
  }

type candidate =
  { language : string
  ; version : string
  ; build : build
  ; files : (string * string) list
  ; root : string
  ; scopes : scope list
  ; excluded : exclusion list
  }
