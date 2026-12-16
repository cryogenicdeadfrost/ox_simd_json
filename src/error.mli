@@ portable

type kind =
  | Empty_input
  | Trailing_garbage
  | Unclosed_string
  | Unescaped_control_char
  | Invalid_utf8
  | Invalid_escape
  | Invalid_unicode_escape
  | Unpaired_surrogate
  | Invalid_number
  | Number_overflow
  | Invalid_literal
  | Unexpected_token
  | Unexpected_eof
  | Expected_colon
  | Expected_comma_or_end
  | Expected_string_key
  | Type_mismatch of
      { expected : string
      ; got : string
      }
  | Missing_field of string
  | Max_depth_exceeded

type t =
  { kind : kind
  ; offset : int
  }

val make : kind -> offset:int -> t
val line_col : string -> offset:int -> int * int
val kind_to_string : kind -> string
val to_string : ?input:string -> t -> string

exception Parse_error of t

type never = |

val fail : kind -> offset:int -> 'a [@@zero_alloc]
val fail_never : kind -> offset:int -> never [@@zero_alloc]
