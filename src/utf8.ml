(* Strict RFC 3629 UTF-8 (Unicode Table 3-7) with a 64B SIMD ASCII fast path. No sloppy
   "starts with 0xC0..0xF7 so probably fine" shortcuts. *)

module V32 = Ocaml_simd_avx.Int8x32
module V16 = Ocaml_simd_sse.Int8x16
module I64u = Stdlib_upstream_compatible.Int64_u

let[@zero_alloc] rec validate_range_loop (s : string) (stop : int) (i : int) : unit =
  if i >= stop
  then ()
  else (
    let b0 = Char.code (String.unsafe_get s i) in
    if b0 < 0x80
    then validate_range_loop s stop (i + 1)
    else if b0 >= 0xC2 && b0 <= 0xDF
    then (
      if i + 2 > stop then Error.fail Invalid_utf8 ~offset:i;
      let b1 = Char.code (String.unsafe_get s (i + 1)) in
      if b1 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 1);
      validate_range_loop s stop (i + 2))
    else if b0 >= 0xE0 && b0 <= 0xEF
    then (
      if i + 3 > stop then Error.fail Invalid_utf8 ~offset:i;
      let b1 = Char.code (String.unsafe_get s (i + 1)) in
      let b2 = Char.code (String.unsafe_get s (i + 2)) in
      let b1_ok =
        if b0 = 0xE0
        then b1 >= 0xA0 && b1 <= 0xBF
        else if b0 = 0xED
        then b1 >= 0x80 && b1 <= 0x9F
        else b1 land 0xC0 = 0x80
      in
      if not b1_ok then Error.fail Invalid_utf8 ~offset:(i + 1);
      if b2 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 2);
      validate_range_loop s stop (i + 3))
    else if b0 >= 0xF0 && b0 <= 0xF4
    then (
      if i + 4 > stop then Error.fail Invalid_utf8 ~offset:i;
      let b1 = Char.code (String.unsafe_get s (i + 1)) in
      let b2 = Char.code (String.unsafe_get s (i + 2)) in
      let b3 = Char.code (String.unsafe_get s (i + 3)) in
      let b1_ok =
        if b0 = 0xF0
        then b1 >= 0x90 && b1 <= 0xBF
        else if b0 = 0xF4
        then b1 >= 0x80 && b1 <= 0x8F
        else b1 land 0xC0 = 0x80
      in
      if not b1_ok then Error.fail Invalid_utf8 ~offset:(i + 1);
      if b2 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 2);
      if b3 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 3);
      validate_range_loop s stop (i + 4))
    else Error.fail Invalid_utf8 ~offset:i)
;;

let[@zero_alloc] validate_range (s : string) ~(pos : int) ~(len : int) : unit =
  validate_range_loop s (pos + len) pos
;;

let[@zero_alloc] [@inline] step_non_ascii (s : string) ~(len : int) (i : int) : int =
  let b0 = Char.code (String.unsafe_get s i) in
  if b0 >= 0xC2 && b0 <= 0xDF
  then (
    if i + 2 > len then Error.fail Invalid_utf8 ~offset:i;
    let b1 = Char.code (String.unsafe_get s (i + 1)) in
    if b1 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 1);
    i + 2)
  else if b0 >= 0xE0 && b0 <= 0xEF
  then (
    if i + 3 > len then Error.fail Invalid_utf8 ~offset:i;
    let b1 = Char.code (String.unsafe_get s (i + 1)) in
    let b2 = Char.code (String.unsafe_get s (i + 2)) in
    let b1_ok =
      if b0 = 0xE0
      then b1 >= 0xA0 && b1 <= 0xBF
      else if b0 = 0xED
      then b1 >= 0x80 && b1 <= 0x9F
      else b1 land 0xC0 = 0x80
    in
    if not b1_ok then Error.fail Invalid_utf8 ~offset:(i + 1);
    if b2 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 2);
    i + 3)
  else if b0 >= 0xF0 && b0 <= 0xF4
  then (
    if i + 4 > len then Error.fail Invalid_utf8 ~offset:i;
    let b1 = Char.code (String.unsafe_get s (i + 1)) in
    let b2 = Char.code (String.unsafe_get s (i + 2)) in
    let b3 = Char.code (String.unsafe_get s (i + 3)) in
    let b1_ok =
      if b0 = 0xF0
      then b1 >= 0x90 && b1 <= 0xBF
      else if b0 = 0xF4
      then b1 >= 0x80 && b1 <= 0x8F
      else b1 land 0xC0 = 0x80
    in
    if not b1_ok then Error.fail Invalid_utf8 ~offset:(i + 1);
    if b2 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 2);
    if b3 land 0xC0 <> 0x80 then Error.fail Invalid_utf8 ~offset:(i + 3);
    i + 4)
  else Error.fail Invalid_utf8 ~offset:i
;;

let[@cold] [@zero_alloc] rec scan_chunk_utf8
  (s : string)
  (len : int)
  (chunk_end : int)
  (j : int)
  : int
  =
  if j >= chunk_end
  then j
  else if Char.code (String.unsafe_get s j) < 0x80
  then scan_chunk_utf8 s len chunk_end (j + 1)
  else scan_chunk_utf8 s len chunk_end (step_non_ascii s ~len j)
;;

let[@zero_alloc] validate_scalar (s : string) : unit =
  validate_range_loop s (String.length s) 0
;;

let[@zero_alloc] rec validate_avx2_loop (s : string) (len : int) (i : int) : unit =
  if i + 64 <= len
  then (
    let v0 = V32.String.unsafe_get s ~byte:i in
    let v1 = V32.String.unsafe_get s ~byte:(i + 32) in
    let hi = V32.movemask (V32.( lor ) v0 v1) in
    if I64u.equal hi #0L
    then validate_avx2_loop s len (i + 64)
    else validate_avx2_loop s len (scan_chunk_utf8 s len (i + 64) i))
  else validate_range_loop s len i
;;

let[@zero_alloc] validate_avx2 (s : string) : unit =
  validate_avx2_loop s (String.length s) 0
;;

let[@zero_alloc] rec validate_sse_loop (s : string) (len : int) (i : int) : unit =
  if i + 32 <= len
  then (
    let v0 = V16.String.unsafe_get s ~byte:i in
    let v1 = V16.String.unsafe_get s ~byte:(i + 16) in
    let hi = V16.movemask (V16.( lor ) v0 v1) in
    if I64u.equal hi #0L
    then validate_sse_loop s len (i + 32)
    else validate_sse_loop s len (scan_chunk_utf8 s len (i + 32) i))
  else validate_range_loop s len i
;;

let[@zero_alloc] validate_sse (s : string) : unit =
  validate_sse_loop s (String.length s) 0
;;
