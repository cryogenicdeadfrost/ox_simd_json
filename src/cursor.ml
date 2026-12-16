[@@@ocaml.flambda_o3]

module I64u = Stdlib_upstream_compatible.Int64_u

module Kind = struct
  type t =
    | Object
    | Array
    | String
    | Number
    | Bool
    | Null

  let to_string = function
    | Object -> "object"
    | Array -> "array"
    | String -> "string"
    | Number -> "number"
    | Bool -> "boolean"
    | Null -> "null"
  ;;
end

type t =
  { global_ input : string
  ; global_ tape : int array
  ; len : int
  ; has_string_escapes : bool
  ; mutable idx : int
  ; mutable depth : int
  ; max_depth : int
  ; global_ scratch : bytes ref
  }

let[@inline always] [@zero_alloc] input (d : t @ local) = d.input

let[@inline always] [@zero_alloc] cur_pos (d : t @ local) : int =
  if d.idx >= d.len then Error.fail Unexpected_eof ~offset:(String.length d.input);
  Array.unsafe_get d.tape d.idx
;;

let[@zero_alloc] current_offset (d : t @ local) = cur_pos d

let[@inline always] [@zero_alloc] is_delim (s : string) (slen : int) (i : int) : bool =
  if i >= slen
  then true
  else (
    match Char.code (String.unsafe_get s i) with
    | 0x20 | 0x09 | 0x0A | 0x0D | 0x2C | 0x5D | 0x7D -> true
    | _ -> false)
;;

let[@inline always] [@zero_alloc] peek_kind (d : t @ local) : Kind.t =
  let pos = cur_pos d in
  match String.unsafe_get d.input pos with
  | '{' -> Object
  | '[' -> Array
  | '"' -> String
  | '-' | '0' .. '9' -> Number
  | 't' | 'f' -> Bool
  | 'n' -> Null
  | _ -> Error.fail Unexpected_token ~offset:pos
;;

let[@cold] [@zero_alloc assume error] type_mismatch (d : t @ local) ~expected =
  let pos = cur_pos d in
  let got =
    match String.unsafe_get d.input pos with
    | '{' -> "object"
    | '[' -> "array"
    | '"' -> "string"
    | '-' | '0' .. '9' -> "number"
    | 't' | 'f' -> "boolean"
    | 'n' -> "null"
    | _ -> "unexpected token"
  in
  Error.fail (Type_mismatch { expected; got }) ~offset:pos
;;

let[@inline] [@zero_alloc] get_bool (d : t @ local) : bool =
  let pos = cur_pos d in
  let s = d.input in
  let slen = String.length s in
  let c0 = Char.code (String.unsafe_get s pos) in
  if c0 = 0x74
  then
    if pos + 4 <= slen
       && Char.code (String.unsafe_get s (pos + 1)) = 0x72
       && Char.code (String.unsafe_get s (pos + 2)) = 0x75
       && Char.code (String.unsafe_get s (pos + 3)) = 0x65
       && is_delim s slen (pos + 4)
    then (
      d.idx <- d.idx + 1;
      true)
    else Error.fail Invalid_literal ~offset:pos
  else if c0 = 0x66
  then
    if pos + 5 <= slen
       && Char.code (String.unsafe_get s (pos + 1)) = 0x61
       && Char.code (String.unsafe_get s (pos + 2)) = 0x6C
       && Char.code (String.unsafe_get s (pos + 3)) = 0x73
       && Char.code (String.unsafe_get s (pos + 4)) = 0x65
       && is_delim s slen (pos + 5)
    then (
      d.idx <- d.idx + 1;
      false)
    else Error.fail Invalid_literal ~offset:pos
  else type_mismatch d ~expected:"boolean"
;;

let[@inline] [@zero_alloc] get_null (d : t @ local) : unit =
  let pos = cur_pos d in
  let s = d.input in
  let slen = String.length s in
  if Char.code (String.unsafe_get s pos) <> 0x6E then type_mismatch d ~expected:"null";
  if pos + 4 <= slen
     && Char.code (String.unsafe_get s (pos + 1)) = 0x75
     && Char.code (String.unsafe_get s (pos + 2)) = 0x6C
     && Char.code (String.unsafe_get s (pos + 3)) = 0x6C
     && is_delim s slen (pos + 4)
  then d.idx <- d.idx + 1
  else Error.fail Invalid_literal ~offset:pos
;;

let[@inline] [@zero_alloc] get_int64_u (d : t @ local) : int64_u =
  let pos = cur_pos d in
  let c0 = Char.code (String.unsafe_get d.input pos) in
  if not (c0 = 0x2D || (c0 >= 0x30 && c0 <= 0x39)) then type_mismatch d ~expected:"number";
  let v = Scalar.Number.parse_int64_u d.input ~pos in
  d.idx <- d.idx + 1;
  v
;;

let[@inline] [@zero_alloc] get_int (d : t @ local) : int =
  let pos = cur_pos d in
  let v = get_int64_u d in
  let min_i = I64u.of_int Int.min_int in
  let max_i = I64u.of_int Int.max_int in
  if I64u.compare v min_i < 0 || I64u.compare v max_i > 0
  then Error.fail Number_overflow ~offset:pos;
  I64u.to_int v
;;

let[@inline] get_float_u (d : t @ local) : float# =
  let pos = cur_pos d in
  let c0 = Char.code (String.unsafe_get d.input pos) in
  if not (c0 = 0x2D || (c0 >= 0x30 && c0 <= 0x39)) then type_mismatch d ~expected:"number";
  let v = Scalar.Number.parse_float_u d.input ~pos in
  d.idx <- d.idx + 1;
  v
;;

let[@inline] get_number_dom (d : t @ local) : Scalar.Number.parsed =
  let pos = cur_pos d in
  let c0 = Char.code (String.unsafe_get d.input pos) in
  if not (c0 = 0x2D || (c0 >= 0x30 && c0 <= 0x39)) then type_mismatch d ~expected:"number";
  let v = Scalar.Number.parse_dom d.input ~pos in
  d.idx <- d.idx + 1;
  v
;;

let[@inline] [@zero_alloc] get_raw_string_slice (d : t @ local) : #(int * int * bool) =
  let pos = cur_pos d in
  if Char.code (String.unsafe_get d.input pos) <> 0x22
  then type_mismatch d ~expected:"string";
  if not d.has_string_escapes
  then (
    let start = pos + 1 in
    let close_quote = String.index_from d.input start '"' in
    d.idx <- d.idx + 1;
    #(start, close_quote - start, false))
  else (
    let #(close_quote, has_esc) = Scalar.Str.scan_and_validate d.input ~open_quote:pos in
    d.idx <- d.idx + 1;
    #(pos + 1, close_quote - pos - 1, has_esc))
;;

let get_string_into_scratch (d : t @ local) : #(bytes * int) =
  let pos = cur_pos d in
  if Char.code (String.unsafe_get d.input pos) <> 0x22
  then type_mismatch d ~expected:"string";
  let n = Scalar.Str.decode_into_bytes d.input ~open_quote:pos ~dst:d.scratch in
  d.idx <- d.idx + 1;
  #(!(d.scratch), n)
;;

let get_string (d : t @ local) : string =
  let pos = cur_pos d in
  if Char.code (String.unsafe_get d.input pos) <> 0x22
  then type_mismatch d ~expected:"string";
  let out =
    if not d.has_string_escapes
    then Scalar.Str.decode_unescaped d.input ~open_quote:pos
    else Scalar.Str.decode_to_string d.input ~open_quote:pos
  in
  d.idx <- d.idx + 1;
  out
;;

let[@inline always] [@zero_alloc] key_equal
  (d : t @ local)
  ~(key_open_quote : int)
  ~(target : string)
  : bool
  =
  if not d.has_string_escapes
  then Scalar.Str.equal_unescaped d.input ~open_quote:key_open_quote ~target
  else Scalar.Str.equal_string d.input ~open_quote:key_open_quote ~target
;;

let[@inline] decode_key (d : t @ local) ~(key_open_quote : int) : string =
  if not d.has_string_escapes
  then Scalar.Str.decode_unescaped d.input ~open_quote:key_open_quote
  else Scalar.Str.decode_to_string d.input ~open_quote:key_open_quote
;;

let[@inline] [@zero_alloc] string_equal (d : t @ local) (target : string) : bool =
  let pos = cur_pos d in
  if Char.code (String.unsafe_get d.input pos) <> 0x22
  then type_mismatch d ~expected:"string";
  let eq =
    if not d.has_string_escapes
    then Scalar.Str.equal_unescaped d.input ~open_quote:pos ~target
    else (
      let eq = Scalar.Str.equal_string d.input ~open_quote:pos ~target in
      if not eq
      then (
        let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:pos in
        ());
      eq)
  in
  d.idx <- d.idx + 1;
  eq
;;

let[@zero_alloc] rec skip_value (d : t @ local) : unit =
  let pos = cur_pos d in
  match String.unsafe_get d.input pos with
  | '{' -> skip_object d pos
  | '[' -> skip_array d pos
  | '"' ->
    if d.has_string_escapes
    then (
      let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:pos in
      ());
    d.idx <- d.idx + 1
  | '-' | '0' .. '9' ->
    let _ = Scalar.Number.validate d.input ~pos in
    d.idx <- d.idx + 1
  | 't' | 'f' -> ignore (get_bool d : bool)
  | 'n' -> get_null d
  | _ -> Error.fail Unexpected_token ~offset:pos

and[@zero_alloc] skip_array_loop (d : t @ local) (depth : int) : unit =
  skip_value d;
  let sep_pos = cur_pos d in
  match Char.code (String.unsafe_get d.input sep_pos) with
  | 0x2C ->
    d.idx <- d.idx + 1;
    skip_array_loop d depth
  | 0x5D ->
    d.idx <- d.idx + 1;
    d.depth <- depth - 1
  | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos

and[@zero_alloc] skip_array (d : t @ local) (open_pos : int) : unit =
  let depth = d.depth + 1 in
  if depth > d.max_depth then Error.fail Max_depth_exceeded ~offset:open_pos;
  d.depth <- depth;
  d.idx <- d.idx + 1;
  let p0 = cur_pos d in
  if Char.code (String.unsafe_get d.input p0) = 0x5D
  then (
    d.idx <- d.idx + 1;
    d.depth <- depth - 1)
  else skip_array_loop d depth

and[@zero_alloc] skip_object_loop (d : t @ local) (depth : int) : unit =
  let kpos = cur_pos d in
  if Char.code (String.unsafe_get d.input kpos) <> 0x22
  then Error.fail Expected_string_key ~offset:kpos;
  if d.has_string_escapes
  then (
    let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:kpos in
    ());
  d.idx <- d.idx + 1;
  let cpos = cur_pos d in
  if Char.code (String.unsafe_get d.input cpos) <> 0x3A
  then Error.fail Expected_colon ~offset:cpos;
  d.idx <- d.idx + 1;
  skip_value d;
  let sep_pos = cur_pos d in
  match Char.code (String.unsafe_get d.input sep_pos) with
  | 0x2C ->
    d.idx <- d.idx + 1;
    skip_object_loop d depth
  | 0x7D ->
    d.idx <- d.idx + 1;
    d.depth <- depth - 1
  | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos

and[@zero_alloc] skip_object (d : t @ local) (open_pos : int) : unit =
  let depth = d.depth + 1 in
  if depth > d.max_depth then Error.fail Max_depth_exceeded ~offset:open_pos;
  d.depth <- depth;
  d.idx <- d.idx + 1;
  let p0 = cur_pos d in
  if Char.code (String.unsafe_get d.input p0) = 0x7D
  then (
    d.idx <- d.idx + 1;
    d.depth <- depth - 1)
  else skip_object_loop d depth
;;

let rec iter_array_loop (d : t @ local) (depth : int) (f : (t @ local -> unit) @ local)
  : unit
  =
  f d;
  let sep_pos = cur_pos d in
  match Char.code (String.unsafe_get d.input sep_pos) with
  | 0x2C ->
    d.idx <- d.idx + 1;
    iter_array_loop d depth f
  | 0x5D ->
    d.idx <- d.idx + 1;
    d.depth <- depth - 1
  | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos
;;

let[@inline] iter_array (d : t @ local) ~(f : (t @ local -> unit) @ local) : unit =
  let open_pos = cur_pos d in
  if Char.code (String.unsafe_get d.input open_pos) <> 0x5B
  then type_mismatch d ~expected:"array";
  let depth = d.depth + 1 in
  if depth > d.max_depth then Error.fail Max_depth_exceeded ~offset:open_pos;
  d.depth <- depth;
  d.idx <- d.idx + 1;
  let p0 = cur_pos d in
  if Char.code (String.unsafe_get d.input p0) = 0x5D
  then (
    d.idx <- d.idx + 1;
    d.depth <- depth - 1)
  else iter_array_loop d depth f
;;

let rec iter_object_loop
  (d : t @ local)
  (depth : int)
  (f : (key_open_quote:int -> t @ local -> unit) @ local)
  : unit
  =
  let kpos = cur_pos d in
  if Char.code (String.unsafe_get d.input kpos) <> 0x22
  then Error.fail Expected_string_key ~offset:kpos;
  if d.has_string_escapes
  then (
    let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:kpos in
    ());
  d.idx <- d.idx + 1;
  let cpos = cur_pos d in
  if Char.code (String.unsafe_get d.input cpos) <> 0x3A
  then Error.fail Expected_colon ~offset:cpos;
  d.idx <- d.idx + 1;
  f ~key_open_quote:kpos d;
  let sep_pos = cur_pos d in
  match Char.code (String.unsafe_get d.input sep_pos) with
  | 0x2C ->
    d.idx <- d.idx + 1;
    iter_object_loop d depth f
  | 0x7D ->
    d.idx <- d.idx + 1;
    d.depth <- depth - 1
  | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos
;;

let[@inline] iter_object
  (d : t @ local)
  ~(f : (key_open_quote:int -> t @ local -> unit) @ local)
  : unit
  =
  let open_pos = cur_pos d in
  if Char.code (String.unsafe_get d.input open_pos) <> 0x7B
  then type_mismatch d ~expected:"object";
  let depth = d.depth + 1 in
  if depth > d.max_depth then Error.fail Max_depth_exceeded ~offset:open_pos;
  d.depth <- depth;
  d.idx <- d.idx + 1;
  let p0 = cur_pos d in
  if Char.code (String.unsafe_get d.input p0) = 0x7D
  then (
    d.idx <- d.idx + 1;
    d.depth <- depth - 1)
  else iter_object_loop d depth f
;;

let[@zero_alloc] rec find_field_loop (d : t @ local) (depth : int) (key : string) : bool =
  let kpos = cur_pos d in
  if Char.code (String.unsafe_get d.input kpos) <> 0x22
  then Error.fail Expected_string_key ~offset:kpos;
  let matched =
    if not d.has_string_escapes
    then Scalar.Str.equal_unescaped d.input ~open_quote:kpos ~target:key
    else (
      let m = Scalar.Str.equal_string d.input ~open_quote:kpos ~target:key in
      if not m
      then (
        let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:kpos in
        ());
      m)
  in
  d.idx <- d.idx + 1;
  let cpos = cur_pos d in
  if Char.code (String.unsafe_get d.input cpos) <> 0x3A
  then Error.fail Expected_colon ~offset:cpos;
  d.idx <- d.idx + 1;
  if matched
  then true
  else (
    skip_value d;
    let sep_pos = cur_pos d in
    match Char.code (String.unsafe_get d.input sep_pos) with
    | 0x2C ->
      d.idx <- d.idx + 1;
      find_field_loop d depth key
    | 0x7D ->
      d.idx <- d.idx + 1;
      d.depth <- depth - 1;
      false
    | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos)
;;

let[@zero_alloc] find_field (d : t @ local) ~(key : string) : bool =
  let open_pos = cur_pos d in
  if Char.code (String.unsafe_get d.input open_pos) <> 0x7B
  then type_mismatch d ~expected:"object";
  let depth = d.depth + 1 in
  if depth > d.max_depth then Error.fail Max_depth_exceeded ~offset:open_pos;
  d.depth <- depth;
  d.idx <- d.idx + 1;
  let p0 = cur_pos d in
  if Char.code (String.unsafe_get d.input p0) = 0x7D
  then (
    d.idx <- d.idx + 1;
    d.depth <- depth - 1;
    false)
  else find_field_loop d depth key
;;

let[@zero_alloc] rec finish_object (d : t @ local) : unit =
  let sep_pos = cur_pos d in
  match Char.code (String.unsafe_get d.input sep_pos) with
  | 0x2C ->
    d.idx <- d.idx + 1;
    let kpos = cur_pos d in
    if Char.code (String.unsafe_get d.input kpos) <> 0x22
    then Error.fail Expected_string_key ~offset:kpos;
    if d.has_string_escapes
    then (
      let #(_, _) = Scalar.Str.scan_and_validate d.input ~open_quote:kpos in
      ());
    d.idx <- d.idx + 1;
    let cpos = cur_pos d in
    if Char.code (String.unsafe_get d.input cpos) <> 0x3A
    then Error.fail Expected_colon ~offset:cpos;
    d.idx <- d.idx + 1;
    skip_value d;
    finish_object d
  | 0x7D ->
    d.idx <- d.idx + 1;
    d.depth <- d.depth - 1
  | _ -> Error.fail Expected_comma_or_end ~offset:sep_pos
;;

let[@inline] [@zero_alloc] finish_exn (d : t @ local) : unit =
  if d.idx < d.len
  then Error.fail Trailing_garbage ~offset:(Array.unsafe_get d.tape d.idx)
;;

let parse_exn (scanner : Scanner.t) (input : string) : t =
  let #(tape, len, has_string_escapes) = Scanner.scan scanner input in
  if len = 0 then Error.fail Empty_input ~offset:0;
  { input
  ; tape
  ; len
  ; has_string_escapes
  ; idx = 0
  ; depth = 0
  ; max_depth = Scanner.max_depth scanner
  ; scratch = Scanner.scratch scanner
  }
;;

let with_doc (scanner : Scanner.t) (input : string) ~(f : (t @ local -> 'a) @ local) : 'a =
  let #(tape, len, has_string_escapes) = Scanner.scan scanner input in
  if len = 0 then Error.fail Empty_input ~offset:0;
  let d =
    stack_
      { input
      ; tape
      ; len
      ; has_string_escapes
      ; idx = 0
      ; depth = 0
      ; max_depth = Scanner.max_depth scanner
      ; scratch = Scanner.scratch scanner
      }
  in
  let res = f d in
  finish_exn d;
  res
;;

let rec iter_ndjson_loop
  (d : t @ local)
  (tape : int array)
  (len : int)
  (f : (t @ local -> unit) @ local)
  (n : int)
  : int
  =
  if d.idx >= len
  then n
  else (
    let before = d.idx in
    f d;
    if d.idx = before
    then Error.fail Unexpected_token ~offset:(Array.unsafe_get tape d.idx);
    iter_ndjson_loop d tape len f (n + 1))
;;

let iter_ndjson (scanner : Scanner.t) (input : string) ~(f : (t @ local -> unit) @ local)
  : int
  =
  let #(tape, len, has_string_escapes) = Scanner.scan scanner input in
  let d =
    stack_
      { input
      ; tape
      ; len
      ; has_string_escapes
      ; idx = 0
      ; depth = 0
      ; max_depth = Scanner.max_depth scanner
      ; scratch = Scanner.scratch scanner
      }
  in
  let n = iter_ndjson_loop d tape len f 0 in
  n
;;

let fold_ndjson
  (scanner : Scanner.t)
  (input : string)
  ~init
  ~(f : ('a -> t @ local -> 'a) @ local)
  : 'a
  =
  let acc = ref init in
  let _ = iter_ndjson scanner input ~f:(fun d -> acc := f !acc d) in
  !acc
;;

let validate_exn (scanner : Scanner.t) (input : string) : unit =
  let #(tape, len, has_string_escapes) = Scanner.scan scanner input in
  if len = 0 then Error.fail Empty_input ~offset:0;
  let d =
    stack_
      { input
      ; tape
      ; len
      ; has_string_escapes
      ; idx = 0
      ; depth = 0
      ; max_depth = Scanner.max_depth scanner
      ; scratch = Scanner.scratch scanner
      }
  in
  skip_value d;
  finish_exn d;
  ()
;;

let validate (scanner : Scanner.t) (input : string) : (unit, Error.t) result =
  try
    validate_exn scanner input;
    Ok ()
  with
  | Error.Parse_error err -> Error err
;;
