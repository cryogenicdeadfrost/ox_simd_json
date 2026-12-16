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

let make kind ~offset = { kind; offset }

let line_col input ~offset =
  let limit = Int.min (Int.max 0 offset) (String.length input) in
  let line = ref 1 in
  let col = ref 1 in
  for i = 0 to limit - 1 do
    if Char.equal (String.unsafe_get input i) '\n'
    then (
      incr line;
      col := 1)
    else incr col
  done;
  !line, !col
;;

let kind_to_string = function
  | Empty_input -> "empty input"
  | Trailing_garbage -> "trailing garbage after root value"
  | Unclosed_string -> "unterminated string literal"
  | Unescaped_control_char -> "unescaped control character (< 0x20) in string"
  | Invalid_utf8 -> "invalid UTF-8 byte sequence"
  | Invalid_escape -> "invalid escape sequence in string"
  | Invalid_unicode_escape -> "invalid \\uXXXX escape"
  | Unpaired_surrogate -> "unpaired UTF-16 surrogate in \\uXXXX escape"
  | Invalid_number -> "malformed JSON number"
  | Number_overflow -> "integer out of signed 64-bit range"
  | Invalid_literal -> "invalid literal (expected true, false, or null)"
  | Unexpected_token -> "unexpected token"
  | Unexpected_eof -> "unexpected end of input"
  | Expected_colon -> "expected ':' after object key"
  | Expected_comma_or_end -> "expected ',' or closing delimiter"
  | Expected_string_key -> "expected string key in object"
  | Type_mismatch { expected; got } ->
    Printf.sprintf "type mismatch: expected %s, got %s" expected got
  | Missing_field name -> Printf.sprintf "missing required field %S" name
  | Max_depth_exceeded -> "nesting depth limit exceeded"
;;

let to_string ?input { kind; offset } =
  let msg = kind_to_string kind in
  match input with
  | None -> Printf.sprintf "JSON error at byte %d: %s" offset msg
  | Some s ->
    let line, col = line_col s ~offset in
    Printf.sprintf "JSON error at line %d, col %d (byte %d): %s" line col offset msg
;;

exception Parse_error of t

type never = |

let[@cold] [@zero_alloc assume error] fail kind ~offset =
  raise (Parse_error { kind; offset })
;;

let[@cold] [@zero_alloc assume error] fail_never kind ~offset : never =
  raise (Parse_error { kind; offset })
;;
