(* Structural JSON scanner: 64B AVX2, 64B SSE4.2, and scalar oracle in one unit so
   bit-math kernels always inline even when Dune passes -opaque in dev mode. *)

[@@@ocaml.flambda_o3]

module I64u = Stdlib_upstream_compatible.Int64_u
module I64x2 = Ocaml_simd_sse.Int64x2
module Tz = Ocaml_intrinsics_kernel.Int64.Unboxed

module Backend = struct
  type t =
    | Avx2
    | Sse
    | Scalar

  let to_string = function
    | Avx2 -> "avx2"
    | Sse -> "sse4.2"
    | Scalar -> "scalar"
  ;;
end

module Bits = struct
  (* Branchless backslash parity (Langdale & Lemire). Looks like 4am black magic, verified
     bit-for-bit against a dumb scalar oracle on 100k masks in tests. *)
  let[@inline always] [@zero_alloc] backslash_escape_mask
    ~(bs : int64_u)
    ~(prev_escaped : int64_u)
    : #(int64_u * int64_u)
    =
    if I64u.equal bs #0L
    then #(prev_escaped, #0L)
    else (
      let even_bits = #0x5555555555555555L in
      let odd_bits = #0xAAAAAAAAAAAAAAAAL in
      let bs_unescaped = I64u.logand bs (I64u.lognot prev_escaped) in
      let starts =
        I64u.logand bs_unescaped (I64u.lognot (I64u.shift_left bs_unescaped 1))
      in
      let even_starts = I64u.logand starts even_bits in
      let odd_starts = I64u.logand starts odd_bits in
      let even_ends = I64u.add even_starts bs_unescaped in
      let odd_ends = I64u.add odd_starts bs_unescaped in
      let non_bs = I64u.lognot bs_unescaped in
      let escaped =
        I64u.logor
          (I64u.logor
             (I64u.logand (I64u.logand even_ends non_bs) odd_bits)
             (I64u.logand (I64u.logand odd_ends non_bs) even_bits))
          prev_escaped
      in
      let next_escaped =
        if I64u.unsigned_compare odd_ends odd_starts < 0 then #1L else #0L
      in
      #(escaped, next_escaped))
  ;;

  (* GF(2)[X] multiply by all-ones = 64-bit prefix XOR in one pclmulqdq. Way cooler than 6
     shift-xors and somehow legal in OCaml now. *)
  let[@inline always] [@zero_alloc] prefix_xor_u64 (x : int64_u) : int64_u =
    let all_ones = I64x2.const1 #0xFFFFFFFFFFFFFFFFL in
    I64x2.mul_without_carry #0L (I64x2.set x #0L) all_ones |> I64x2.extract0
  ;;

  let[@zero_alloc] rec extract_loop
    (tape : int array)
    (base : int)
    (m : int64_u)
    (idx : int)
    : int
    =
    if I64u.equal m #0L
    then idx
    else (
      let tz0 = I64u.to_int (Tz.count_trailing_zeros m) in
      Array.unsafe_set tape idx (base + tz0);
      let m1 = I64u.logand m (I64u.sub m #1L) in
      if I64u.equal m1 #0L
      then idx + 1
      else (
        let tz1 = I64u.to_int (Tz.count_trailing_zeros m1) in
        Array.unsafe_set tape (idx + 1) (base + tz1);
        let m2 = I64u.logand m1 (I64u.sub m1 #1L) in
        if I64u.equal m2 #0L
        then idx + 2
        else (
          let tz2 = I64u.to_int (Tz.count_trailing_zeros m2) in
          Array.unsafe_set tape (idx + 2) (base + tz2);
          let m3 = I64u.logand m2 (I64u.sub m2 #1L) in
          if I64u.equal m3 #0L
          then idx + 3
          else (
            let tz3 = I64u.to_int (Tz.count_trailing_zeros m3) in
            Array.unsafe_set tape (idx + 3) (base + tz3);
            extract_loop tape base (I64u.logand m3 (I64u.sub m3 #1L)) (idx + 4)))))
  ;;

  let[@inline always] [@zero_alloc] extract_bits
    ~(tape : int array)
    ~(count : int)
    ~(base : int)
    ~(mask : int64_u)
    : int
    =
    extract_loop tape base mask count
  ;;
end

let[@cold] [@zero_alloc] rec scan_non_ascii_chunk
  (input : string)
  (len : int)
  (chunk_end : int)
  (j : int)
  : int
  =
  if j >= chunk_end
  then j
  else if Char.code (String.unsafe_get input j) < 0x80
  then scan_non_ascii_chunk input len chunk_end (j + 1)
  else scan_non_ascii_chunk input len chunk_end (Utf8.step_non_ascii input ~len j)
;;

module Avx2 = struct
  module V32 = Ocaml_simd_avx.Int8x32
  module I16 = Ocaml_simd_avx.Int16x16

  (* Nibble LUT bits: 0x01=' ', 0x02=\t\n\r, 0x04=[]{}, 0x08=':', 0x10=',' *)
  let[@inline always] lo_lut () : int8x32# =
    V32.const
      #0x01s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x02s
      #0x0As
      #0x04s
      #0x10s
      #0x06s
      #0x00s
      #0x00s
      #0x01s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x02s
      #0x0As
      #0x04s
      #0x10s
      #0x06s
      #0x00s
      #0x00s
  ;;

  let[@inline always] hi_lut () : int8x32# =
    V32.const
      #0x02s
      #0x00s
      #0x11s
      #0x08s
      #0x00s
      #0x04s
      #0x00s
      #0x04s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x02s
      #0x00s
      #0x11s
      #0x08s
      #0x00s
      #0x04s
      #0x00s
      #0x04s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
  ;;

  let[@inline always] [@zero_alloc] classify_32 (v : int8x32#) : int8x32# =
    let mask_0f = V32.const1 #0x0Fs in
    let lo = V32.( land ) v mask_0f in
    let hi =
      V32.( land )
        (V32.of_int16x16_bits (I16.shifti_right_logical #4L (I16.of_int8x32_bits v)))
        mask_0f
    in
    V32.( land )
      (V32.shuffle_lanes ~pattern:lo (lo_lut ()))
      (V32.shuffle_lanes ~pattern:hi (hi_lut ()))
  ;;

  let[@inline always] [@zero_alloc] combine_32 (m0 : int64_u) (m1 : int64_u) : int64_u =
    I64u.logor m0 (I64u.shift_left m1 32)
  ;;

  let[@inline always] [@zero_alloc] process_block
    ~(v0 : int8x32#)
    ~(v1 : int8x32#)
    ~(base : int)
    ~(tape : int array)
    ~(count : int)
    ~(prev_escaped : int64_u)
    ~(prev_in_string : int64_u)
    ~(prev_scalar : int64_u)
    ~(any_str_bs : int64_u)
    : #(int * int64_u * int64_u * int64_u * int64_u)
    =
    let v_quote = V32.const1 #0x22s in
    let v_bs = V32.const1 #0x5Cs in
    let v_zero = V32.zero in
    let v_1f = V32.const1 #0x1Fs in
    let v_three = V32.const1 #0x03s in
    let quotes =
      combine_32
        (V32.movemask (V32.equal v0 v_quote))
        (V32.movemask (V32.equal v1 v_quote))
    in
    let bs =
      combine_32 (V32.movemask (V32.equal v0 v_bs)) (V32.movemask (V32.equal v1 v_bs))
    in
    let #(escaped, next_escaped) = Bits.backslash_escape_mask ~bs ~prev_escaped in
    let real_quotes = I64u.logand quotes (I64u.lognot escaped) in
    let in_string = I64u.logxor (Bits.prefix_xor_u64 real_quotes) prev_in_string in
    let next_in_string = I64u.shift_right in_string 63 in
    let any_str_bs' = I64u.logor any_str_bs (I64u.logand bs in_string) in
    let ctrl =
      combine_32
        (V32.movemask (V32.equal (V32.sub_saturating_unsigned v0 v_1f) v_zero))
        (V32.movemask (V32.equal (V32.sub_saturating_unsigned v1 v_1f) v_zero))
    in
    let bad_ctrl = I64u.logand ctrl in_string in
    if not (I64u.equal bad_ctrl #0L)
    then (
      let tz = I64u.to_int (Tz.count_trailing_zeros bad_ctrl) in
      Error.fail Unescaped_control_char ~offset:(base + tz));
    let c0 = classify_32 v0 in
    let c1 = classify_32 v1 in
    (* c > 0 => ws or op; c > 3 => op only *)
    let op_or_ws =
      combine_32 (V32.movemask (V32.( > ) c0 v_zero)) (V32.movemask (V32.( > ) c1 v_zero))
    in
    let op_mask =
      combine_32
        (V32.movemask (V32.( > ) c0 v_three))
        (V32.movemask (V32.( > ) c1 v_three))
    in
    let outside = I64u.lognot (I64u.logor in_string real_quotes) in
    let ops = I64u.logand op_mask outside in
    let scalars = I64u.logand outside (I64u.lognot op_or_ws) in
    let prev_was_scalar = I64u.logor (I64u.shift_left scalars 1) prev_scalar in
    let next_scalar = I64u.shift_right_logical scalars 63 in
    let scalar_starts = I64u.logand scalars (I64u.lognot prev_was_scalar) in
    let open_quotes = I64u.logand real_quotes in_string in
    let structurals = I64u.logor (I64u.logor ops open_quotes) scalar_starts in
    let count' = Bits.extract_bits ~tape ~count ~base ~mask:structurals in
    #(count', next_escaped, next_in_string, next_scalar, any_str_bs')
  ;;

  let[@zero_alloc] rec loop
    (input : string)
    (tape : int array)
    (pad64 : bytes)
    (len : int)
    (i : int)
    (count : int)
    (prev_escaped : int64_u)
    (prev_in_string : int64_u)
    (prev_scalar : int64_u)
    (any_str_bs : int64_u)
    (utf8_upto : int)
    : #(int * bool)
    =
    if i + 64 <= len
    then (
      let v0 = V32.String.unsafe_get input ~byte:i in
      let v1 = V32.String.unsafe_get input ~byte:(i + 32) in
      let utf8_upto' =
        if I64u.equal (V32.movemask (V32.( lor ) v0 v1)) #0L
        then utf8_upto
        else
          scan_non_ascii_chunk input len (i + 64) (if utf8_upto > i then utf8_upto else i)
      in
      let #(count', next_escaped, next_in_string, next_scalar, any_str_bs') =
        process_block
          ~v0
          ~v1
          ~base:i
          ~tape
          ~count
          ~prev_escaped
          ~prev_in_string
          ~prev_scalar
          ~any_str_bs
      in
      loop
        input
        tape
        pad64
        len
        (i + 64)
        count'
        next_escaped
        next_in_string
        next_scalar
        any_str_bs'
        utf8_upto')
    else (
      let rem = len - i in
      if rem > 0
      then (
        let utf8_start = if utf8_upto > i then utf8_upto else i in
        if utf8_start < len
        then Utf8.validate_range input ~pos:utf8_start ~len:(len - utf8_start);
        Bytes.blit_string input i pad64 0 rem;
        Bytes.fill pad64 rem (64 - rem) ' ';
        let v0 = V32.Bytes.unsafe_get pad64 ~byte:0 in
        let v1 = V32.Bytes.unsafe_get pad64 ~byte:32 in
        let #(count', _, final_in_string, _, any_str_bs') =
          process_block
            ~v0
            ~v1
            ~base:i
            ~tape
            ~count
            ~prev_escaped
            ~prev_in_string
            ~prev_scalar
            ~any_str_bs
        in
        if not (I64u.equal final_in_string #0L)
        then Error.fail Unclosed_string ~offset:(len - 1);
        #(count', not (I64u.equal any_str_bs' #0L)))
      else (
        if not (I64u.equal prev_in_string #0L)
        then Error.fail Unclosed_string ~offset:(len - 1);
        #(count, not (I64u.equal any_str_bs #0L))))
  ;;

  let[@zero_alloc] index ~(input : string) ~(tape : int array) ~(pad64 : bytes)
    : #(int * bool)
    =
    loop input tape pad64 (String.length input) 0 0 #0L #0L #0L #0L 0
  ;;
end

module Sse = struct
  module V16 = Ocaml_simd_sse.Int8x16
  module I16 = Ocaml_simd_sse.Int16x8

  let[@inline always] lo_lut () : int8x16# =
    V16.const
      #0x01s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x02s
      #0x0As
      #0x04s
      #0x10s
      #0x06s
      #0x00s
      #0x00s
  ;;

  let[@inline always] hi_lut () : int8x16# =
    V16.const
      #0x02s
      #0x00s
      #0x11s
      #0x08s
      #0x00s
      #0x04s
      #0x00s
      #0x04s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
      #0x00s
  ;;

  let[@inline always] [@zero_alloc] classify_16 (v : int8x16#) : int8x16# =
    let mask_0f = V16.const1 #0x0Fs in
    let lo = V16.( land ) v mask_0f in
    let hi =
      V16.( land )
        (V16.of_int16x8_bits (I16.shifti_right_logical #4L (I16.of_int8x16_bits v)))
        mask_0f
    in
    V16.( land )
      (V16.shuffle ~pattern:lo (lo_lut ()))
      (V16.shuffle ~pattern:hi (hi_lut ()))
  ;;

  let[@inline always] [@zero_alloc] combine_16
    (m0 : int64_u)
    (m1 : int64_u)
    (m2 : int64_u)
    (m3 : int64_u)
    : int64_u
    =
    I64u.logor
      (I64u.logor m0 (I64u.shift_left m1 16))
      (I64u.logor (I64u.shift_left m2 32) (I64u.shift_left m3 48))
  ;;

  let[@inline always] [@zero_alloc] process_block
    ~(v0 : int8x16#)
    ~(v1 : int8x16#)
    ~(v2 : int8x16#)
    ~(v3 : int8x16#)
    ~(base : int)
    ~(tape : int array)
    ~(count : int)
    ~(prev_escaped : int64_u)
    ~(prev_in_string : int64_u)
    ~(prev_scalar : int64_u)
    ~(any_str_bs : int64_u)
    : #(int * int64_u * int64_u * int64_u * int64_u)
    =
    let v_quote = V16.const1 #0x22s in
    let v_bs = V16.const1 #0x5Cs in
    let v_zero = V16.zero in
    let v_1f = V16.const1 #0x1Fs in
    let v_three = V16.const1 #0x03s in
    let quotes =
      combine_16
        (V16.movemask (V16.equal v0 v_quote))
        (V16.movemask (V16.equal v1 v_quote))
        (V16.movemask (V16.equal v2 v_quote))
        (V16.movemask (V16.equal v3 v_quote))
    in
    let bs =
      combine_16
        (V16.movemask (V16.equal v0 v_bs))
        (V16.movemask (V16.equal v1 v_bs))
        (V16.movemask (V16.equal v2 v_bs))
        (V16.movemask (V16.equal v3 v_bs))
    in
    let #(escaped, next_escaped) = Bits.backslash_escape_mask ~bs ~prev_escaped in
    let real_quotes = I64u.logand quotes (I64u.lognot escaped) in
    let in_string = I64u.logxor (Bits.prefix_xor_u64 real_quotes) prev_in_string in
    let next_in_string = I64u.shift_right in_string 63 in
    let any_str_bs' = I64u.logor any_str_bs (I64u.logand bs in_string) in
    let ctrl =
      combine_16
        (V16.movemask (V16.equal (V16.sub_saturating_unsigned v0 v_1f) v_zero))
        (V16.movemask (V16.equal (V16.sub_saturating_unsigned v1 v_1f) v_zero))
        (V16.movemask (V16.equal (V16.sub_saturating_unsigned v2 v_1f) v_zero))
        (V16.movemask (V16.equal (V16.sub_saturating_unsigned v3 v_1f) v_zero))
    in
    let bad_ctrl = I64u.logand ctrl in_string in
    if not (I64u.equal bad_ctrl #0L)
    then (
      let tz = I64u.to_int (Tz.count_trailing_zeros bad_ctrl) in
      Error.fail Unescaped_control_char ~offset:(base + tz));
    let c0 = classify_16 v0 in
    let c1 = classify_16 v1 in
    let c2 = classify_16 v2 in
    let c3 = classify_16 v3 in
    let op_or_ws =
      combine_16
        (V16.movemask (V16.( > ) c0 v_zero))
        (V16.movemask (V16.( > ) c1 v_zero))
        (V16.movemask (V16.( > ) c2 v_zero))
        (V16.movemask (V16.( > ) c3 v_zero))
    in
    let op_mask =
      combine_16
        (V16.movemask (V16.( > ) c0 v_three))
        (V16.movemask (V16.( > ) c1 v_three))
        (V16.movemask (V16.( > ) c2 v_three))
        (V16.movemask (V16.( > ) c3 v_three))
    in
    let outside = I64u.lognot (I64u.logor in_string real_quotes) in
    let ops = I64u.logand op_mask outside in
    let scalars = I64u.logand outside (I64u.lognot op_or_ws) in
    let prev_was_scalar = I64u.logor (I64u.shift_left scalars 1) prev_scalar in
    let next_scalar = I64u.shift_right_logical scalars 63 in
    let scalar_starts = I64u.logand scalars (I64u.lognot prev_was_scalar) in
    let open_quotes = I64u.logand real_quotes in_string in
    let structurals = I64u.logor (I64u.logor ops open_quotes) scalar_starts in
    let count' = Bits.extract_bits ~tape ~count ~base ~mask:structurals in
    #(count', next_escaped, next_in_string, next_scalar, any_str_bs')
  ;;

  let[@zero_alloc] rec loop
    (input : string)
    (tape : int array)
    (pad64 : bytes)
    (len : int)
    (i : int)
    (count : int)
    (prev_escaped : int64_u)
    (prev_in_string : int64_u)
    (prev_scalar : int64_u)
    (any_str_bs : int64_u)
    (utf8_upto : int)
    : #(int * bool)
    =
    if i + 64 <= len
    then (
      let v0 = V16.String.unsafe_get input ~byte:i in
      let v1 = V16.String.unsafe_get input ~byte:(i + 16) in
      let v2 = V16.String.unsafe_get input ~byte:(i + 32) in
      let v3 = V16.String.unsafe_get input ~byte:(i + 48) in
      let utf8_upto' =
        let hi = V16.movemask (V16.( lor ) (V16.( lor ) v0 v1) (V16.( lor ) v2 v3)) in
        if I64u.equal hi #0L
        then utf8_upto
        else
          scan_non_ascii_chunk input len (i + 64) (if utf8_upto > i then utf8_upto else i)
      in
      let #(count', next_escaped, next_in_string, next_scalar, any_str_bs') =
        process_block
          ~v0
          ~v1
          ~v2
          ~v3
          ~base:i
          ~tape
          ~count
          ~prev_escaped
          ~prev_in_string
          ~prev_scalar
          ~any_str_bs
      in
      loop
        input
        tape
        pad64
        len
        (i + 64)
        count'
        next_escaped
        next_in_string
        next_scalar
        any_str_bs'
        utf8_upto')
    else (
      let rem = len - i in
      if rem > 0
      then (
        let utf8_start = if utf8_upto > i then utf8_upto else i in
        if utf8_start < len
        then Utf8.validate_range input ~pos:utf8_start ~len:(len - utf8_start);
        Bytes.blit_string input i pad64 0 rem;
        Bytes.fill pad64 rem (64 - rem) ' ';
        let v0 = V16.Bytes.unsafe_get pad64 ~byte:0 in
        let v1 = V16.Bytes.unsafe_get pad64 ~byte:16 in
        let v2 = V16.Bytes.unsafe_get pad64 ~byte:32 in
        let v3 = V16.Bytes.unsafe_get pad64 ~byte:48 in
        let #(count', _, final_in_string, _, any_str_bs') =
          process_block
            ~v0
            ~v1
            ~v2
            ~v3
            ~base:i
            ~tape
            ~count
            ~prev_escaped
            ~prev_in_string
            ~prev_scalar
            ~any_str_bs
        in
        if not (I64u.equal final_in_string #0L)
        then Error.fail Unclosed_string ~offset:(len - 1);
        #(count', not (I64u.equal any_str_bs' #0L)))
      else (
        if not (I64u.equal prev_in_string #0L)
        then Error.fail Unclosed_string ~offset:(len - 1);
        #(count, not (I64u.equal any_str_bs #0L))))
  ;;

  let[@zero_alloc] index ~(input : string) ~(tape : int array) ~(pad64 : bytes)
    : #(int * bool)
    =
    loop input tape pad64 (String.length input) 0 0 #0L #0L #0L #0L 0
  ;;
end

module Scalar = struct
  let[@zero_alloc] rec scan_loop
    (input : string)
    (tape : int array)
    (len : int)
    (i : int)
    (count : int)
    (in_string : bool)
    (escaped : bool)
    (prev_scalar : bool)
    (any_bs : bool)
    : #(int * bool)
    =
    if i >= len
    then (
      if in_string then Error.fail Unclosed_string ~offset:(len - 1);
      #(count, any_bs))
    else (
      let c = Char.code (String.unsafe_get input i) in
      if in_string
      then
        if escaped
        then (
          if c < 0x20 then Error.fail Unescaped_control_char ~offset:i;
          scan_loop input tape len (i + 1) count true false false any_bs)
        else if c = 0x5C
        then scan_loop input tape len (i + 1) count true true false true
        else if c = 0x22
        then scan_loop input tape len (i + 1) count false false false any_bs
        else if c < 0x20
        then (
          match Error.fail_never Unescaped_control_char ~offset:i with
          | _ -> .)
        else scan_loop input tape len (i + 1) count true false false any_bs
      else (
        match c with
        | 0x22 ->
          Array.unsafe_set tape count i;
          scan_loop input tape len (i + 1) (count + 1) true false false any_bs
        | 0x7B | 0x7D | 0x5B | 0x5D | 0x3A | 0x2C ->
          Array.unsafe_set tape count i;
          scan_loop input tape len (i + 1) (count + 1) false false false any_bs
        | 0x20 | 0x09 | 0x0A | 0x0D ->
          scan_loop input tape len (i + 1) count false false false any_bs
        | _ ->
          if prev_scalar
          then scan_loop input tape len (i + 1) count false false true any_bs
          else (
            Array.unsafe_set tape count i;
            scan_loop input tape len (i + 1) (count + 1) false false true any_bs)))
  ;;

  let[@zero_alloc] index ~(input : string) ~(tape : int array) : #(int * bool) =
    let len = String.length input in
    Utf8.validate_scalar input;
    scan_loop input tape len 0 0 false false false false
  ;;
end

type t =
  { backend : Backend.t
  ; max_depth : int
  ; mutable tape : int array
  ; pad64 : bytes
  ; scratch : bytes ref
  }

let create ?(backend = Backend.Avx2) ?(initial_capacity = 1024) ?(max_depth = 1024) () =
  let cap = Int.max 128 initial_capacity in
  { backend
  ; max_depth = Int.max 1 max_depth
  ; tape = Array.make cap 0
  ; pad64 = Bytes.make 64 ' '
  ; scratch = ref (Bytes.create 256)
  }
;;

let backend t = t.backend
let max_depth t = t.max_depth
let scratch t = t.scratch

let[@cold] grow_tape t needed =
  let new_cap = Int.max needed (Array.length t.tape * 2) in
  t.tape <- Array.make new_cap 0
;;

let[@inline] ensure_capacity t input_len =
  let needed = input_len + 64 in
  if Array.length t.tape < needed then grow_tape t needed
;;

let scan t input =
  let input_len = String.length input in
  ensure_capacity t input_len;
  let tape = t.tape in
  let #(count, has_string_escapes) =
    match t.backend with
    | Avx2 -> Avx2.index ~input ~tape ~pad64:t.pad64
    | Sse -> Sse.index ~input ~tape ~pad64:t.pad64
    | Scalar -> Scalar.index ~input ~tape
  in
  #(tape, count, has_string_escapes)
;;
