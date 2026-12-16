[@@@ocaml.flambda_o3]

module I64u = Stdlib_upstream_compatible.Int64_u
module F64u = Stdlib_upstream_compatible.Float_u
module V16 = Ocaml_simd_sse.Int8x16
module Tz = Ocaml_intrinsics_kernel.Int64.Unboxed

module Number = struct
  let[@inline always] [@zero_alloc] is_digit (c : int) : bool = c >= 0x30 && c <= 0x39

  let[@inline always] [@zero_alloc] is_delim (s : string) (len : int) (i : int) : bool =
    if i >= len
    then true
    else (
      match Char.code (String.unsafe_get s i) with
      | 0x20 | 0x09 | 0x0A | 0x0D | 0x2C | 0x5D | 0x7D -> true
      | _ -> false)
  ;;

  (* 5^22 < 2^53 so 10^0..10^22 are exact in IEEE-754 double. Past 22, double rounding
     ruins your day so we bail to strtod instead of pretending. *)
  let[@inline always] [@zero_alloc] exact_pow10_u (e : int) : float# =
    match e with
    | 0 -> #1e0
    | 1 -> #1e1
    | 2 -> #1e2
    | 3 -> #1e3
    | 4 -> #1e4
    | 5 -> #1e5
    | 6 -> #1e6
    | 7 -> #1e7
    | 8 -> #1e8
    | 9 -> #1e9
    | 10 -> #1e10
    | 11 -> #1e11
    | 12 -> #1e12
    | 13 -> #1e13
    | 14 -> #1e14
    | 15 -> #1e15
    | 16 -> #1e16
    | 17 -> #1e17
    | 18 -> #1e18
    | 19 -> #1e19
    | 20 -> #1e20
    | 21 -> #1e21
    | _ -> #1e22
  ;;

  let[@zero_alloc] rec skip_digits (s : string) (len : int) (j : int) : int =
    if j < len && is_digit (Char.code (String.unsafe_get s j))
    then skip_digits s len (j + 1)
    else j
  ;;

  let[@zero_alloc] validate (s : string) ~(pos : int) : int =
    let len = String.length s in
    if pos >= len then Error.fail Invalid_number ~offset:pos;
    let i = if Char.code (String.unsafe_get s pos) = 0x2D then pos + 1 else pos in
    if i >= len then Error.fail Invalid_number ~offset:pos;
    let c0 = Char.code (String.unsafe_get s i) in
    let i =
      if c0 = 0x30
      then i + 1
      else if c0 >= 0x31 && c0 <= 0x39
      then skip_digits s len (i + 1)
      else Error.fail Invalid_number ~offset:pos
    in
    let i =
      if i < len && Char.code (String.unsafe_get s i) = 0x2E
      then (
        let j = i + 1 in
        if j >= len || not (is_digit (Char.code (String.unsafe_get s j)))
        then Error.fail Invalid_number ~offset:j;
        skip_digits s len (j + 1))
      else i
    in
    let i =
      if i < len
         &&
         let ce = Char.code (String.unsafe_get s i) in
         ce = 0x65 || ce = 0x45
      then (
        let j = i + 1 in
        let j =
          if j < len
             &&
             let cs = Char.code (String.unsafe_get s j) in
             cs = 0x2B || cs = 0x2D
          then j + 1
          else j
        in
        if j >= len || not (is_digit (Char.code (String.unsafe_get s j)))
        then Error.fail Invalid_number ~offset:j;
        skip_digits s len (j + 1))
      else i
    in
    if not (is_delim s len i) then Error.fail Invalid_number ~offset:i;
    i
  ;;

  (* Accumulate negative int64_u so Int64.min_int (-2^63) doesn't blow up on sign flip. *)
  let[@zero_alloc] rec parse_int64_loop
    (s : string)
    (len : int)
    (pos : int)
    (is_neg : bool)
    (cutoff : int64_u)
    (max_last_digit : int)
    (j : int)
    (acc : int64_u)
    : int64_u
    =
    if j < len
    then (
      let c = Char.code (String.unsafe_get s j) in
      if is_digit c
      then (
        let d = c - 48 in
        let cmp = I64u.compare acc cutoff in
        if cmp < 0 || (cmp = 0 && d > max_last_digit)
        then Error.fail Number_overflow ~offset:pos;
        let acc' = I64u.sub (I64u.mul acc #10L) (I64u.of_int d) in
        parse_int64_loop s len pos is_neg cutoff max_last_digit (j + 1) acc')
      else (
        if not (is_delim s len j) then Error.fail Invalid_number ~offset:j;
        if is_neg then acc else I64u.neg acc))
    else if is_neg
    then acc
    else I64u.neg acc
  ;;

  let[@zero_alloc] parse_int64_u (s : string) ~(pos : int) : int64_u =
    let len = String.length s in
    if pos >= len then Error.fail Invalid_number ~offset:pos;
    let is_neg = Char.code (String.unsafe_get s pos) = 0x2D in
    let i = if is_neg then pos + 1 else pos in
    if i >= len then Error.fail Invalid_number ~offset:pos;
    let c0 = Char.code (String.unsafe_get s i) in
    if c0 = 0x30
    then (
      let next = i + 1 in
      if not (is_delim s len next) then Error.fail Invalid_number ~offset:next;
      #0L)
    else if c0 < 0x31 || c0 > 0x39
    then (
      match Error.fail_never Invalid_number ~offset:pos with
      | _ -> .)
    else (
      let cutoff = I64u.neg #922337203685477580L in
      let max_last_digit = if is_neg then 8 else 7 in
      parse_int64_loop
        s
        len
        pos
        is_neg
        cutoff
        max_last_digit
        (i + 1)
        (I64u.of_int (-(c0 - 48))))
  ;;

  let[@cold] parse_float_slow (s : string) ~(pos : int) ~(end_pos : int) : float# =
    F64u.of_float (Stdlib.float_of_string (String.sub s pos (end_pos - pos)))
  ;;

  let[@zero_alloc] rec scan_int_digits
    (s : string)
    (len : int)
    (j : int)
    (mant : int)
    (sig_digits : int)
    (too_many : bool)
    (exp10 : int)
    : #(int * int * int * bool * int)
    =
    if j < len
    then (
      let c = Char.code (String.unsafe_get s j) in
      if is_digit c
      then (
        let d = c - 48 in
        if mant = 0 && d = 0
        then scan_int_digits s len (j + 1) 0 0 too_many exp10
        else if sig_digits < 15
        then
          scan_int_digits s len (j + 1) ((mant * 10) + d) (sig_digits + 1) too_many exp10
        else scan_int_digits s len (j + 1) mant sig_digits (too_many || d <> 0) (exp10 + 1))
      else #(j, mant, sig_digits, too_many, exp10))
    else #(j, mant, sig_digits, too_many, exp10)
  ;;

  let[@zero_alloc] rec scan_frac_digits
    (s : string)
    (len : int)
    (j : int)
    (mant : int)
    (sig_digits : int)
    (too_many : bool)
    (exp10 : int)
    : #(int * int * int * bool * int)
    =
    if j < len
    then (
      let c = Char.code (String.unsafe_get s j) in
      if is_digit c
      then (
        let d = c - 48 in
        if mant = 0 && d = 0
        then scan_frac_digits s len (j + 1) 0 0 too_many (exp10 - 1)
        else if sig_digits < 15
        then
          scan_frac_digits
            s
            len
            (j + 1)
            ((mant * 10) + d)
            (sig_digits + 1)
            too_many
            (exp10 - 1)
        else scan_frac_digits s len (j + 1) mant sig_digits (too_many || d <> 0) exp10)
      else #(j, mant, sig_digits, too_many, exp10))
    else #(j, mant, sig_digits, too_many, exp10)
  ;;

  let[@zero_alloc] rec scan_exp_digits (s : string) (len : int) (j : int) (e : int)
    : #(int * int)
    =
    if j < len
    then (
      let c = Char.code (String.unsafe_get s j) in
      if is_digit c
      then (
        let e' = if e < 10_000 then (e * 10) + (c - 48) else e in
        scan_exp_digits s len (j + 1) e')
      else #(j, e))
    else #(j, e)
  ;;

  let[@inline always] [@zero_alloc] clinger_scale
    (mant : int)
    (exp10 : int)
    (is_neg : bool)
    : float#
    =
    let base = F64u.of_int mant in
    let scaled =
      if exp10 >= 0
      then F64u.mul base (exact_pow10_u exp10)
      else F64u.div base (exact_pow10_u (-exp10))
    in
    if is_neg then F64u.neg scaled else scaled
  ;;

  let parse_float_u (s : string) ~(pos : int) : float# =
    let len = String.length s in
    if pos >= len then Error.fail Invalid_number ~offset:pos;
    let is_neg = Char.code (String.unsafe_get s pos) = 0x2D in
    let i = if is_neg then pos + 1 else pos in
    if i >= len then Error.fail Invalid_number ~offset:pos;
    let c0 = Char.code (String.unsafe_get s i) in
    let #(i, mant, sig_digits, too_many, exp10) =
      if c0 = 0x30
      then #(i + 1, 0, 0, false, 0)
      else if c0 >= 0x31 && c0 <= 0x39
      then scan_int_digits s len (i + 1) (c0 - 48) 1 false 0
      else (
        match Error.fail_never Invalid_number ~offset:pos with
        | _ -> .)
    in
    let #(i, mant, _sig_digits, too_many, exp10) =
      if i < len && Char.code (String.unsafe_get s i) = 0x2E
      then (
        let j = i + 1 in
        if j >= len || not (is_digit (Char.code (String.unsafe_get s j)))
        then Error.fail Invalid_number ~offset:j;
        scan_frac_digits s len j mant sig_digits too_many exp10)
      else #(i, mant, sig_digits, too_many, exp10)
    in
    let #(i, exp10) =
      if i < len
         &&
         let ce = Char.code (String.unsafe_get s i) in
         ce = 0x65 || ce = 0x45
      then (
        let j = i + 1 in
        let #(j, exp_neg) =
          if j < len
          then (
            let cs = Char.code (String.unsafe_get s j) in
            if cs = 0x2D
            then #(j + 1, true)
            else if cs = 0x2B
            then #(j + 1, false)
            else #(j, false))
          else #(j, false)
        in
        if j >= len || not (is_digit (Char.code (String.unsafe_get s j)))
        then Error.fail Invalid_number ~offset:j;
        let #(j', e) = scan_exp_digits s len j 0 in
        #(j', exp10 + if exp_neg then -e else e))
      else #(i, exp10)
    in
    if not (is_delim s len i) then Error.fail Invalid_number ~offset:i;
    if mant = 0
    then if is_neg then F64u.neg #0.0 else #0.0
    else if (not too_many) && exp10 >= -22 && exp10 <= 22
    then clinger_scale mant exp10 is_neg
    else parse_float_slow s ~pos ~end_pos:i
  ;;

  type parsed =
    | Int64 of int64
    | Float of float

  let parse_dom (s : string) ~(pos : int) : parsed =
    let len = String.length s in
    if pos >= len then Error.fail Invalid_number ~offset:pos;
    let start = if Char.code (String.unsafe_get s pos) = 0x2D then pos + 1 else pos in
    let j = skip_digits s len start in
    let is_float_syntax =
      j < len
      &&
      match Char.code (String.unsafe_get s j) with
      | 0x2E | 0x65 | 0x45 -> true
      | _ -> false
    in
    if is_float_syntax
       || (Char.code (String.unsafe_get s pos) = 0x2D
           && pos + 1 < len
           && Char.code (String.unsafe_get s (pos + 1)) = 0x30)
    then Float (F64u.to_float (parse_float_u s ~pos))
    else (
      try Int64 (I64u.to_int64 (parse_int64_u s ~pos)) with
      | Error.Parse_error { kind = Number_overflow; _ } ->
        Float (F64u.to_float (parse_float_u s ~pos)))
  ;;
end

module Str = struct
  let[@inline always] [@zero_alloc] hex_nibble (c : char) : int =
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ -> -1
  ;;

  let[@inline always] [@zero_alloc] parse_hex4 (s : string) ~(pos : int) ~(len : int)
    : int
    =
    if pos + 4 > len
    then Error.fail Invalid_unicode_escape ~offset:pos
    else (
      let a = hex_nibble (String.unsafe_get s pos) in
      let b = hex_nibble (String.unsafe_get s (pos + 1)) in
      let c = hex_nibble (String.unsafe_get s (pos + 2)) in
      let d = hex_nibble (String.unsafe_get s (pos + 3)) in
      if a lor b lor c lor d < 0
      then Error.fail Invalid_unicode_escape ~offset:pos
      else (a lsl 12) lor (b lsl 8) lor (c lsl 4) lor d)
  ;;

  let[@inline] [@zero_alloc] validate_escape (s : string) ~(pos : int) ~(len : int) : int =
    let next = pos + 1 in
    if next >= len then Error.fail Unclosed_string ~offset:pos;
    match String.unsafe_get s next with
    | '"' | '\\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' -> next + 1
    | 'u' ->
      let cp = parse_hex4 s ~pos:(next + 1) ~len in
      let after_u = next + 5 in
      if cp >= 0xD800 && cp <= 0xDBFF
      then (
        if after_u + 6 > len
           || Char.code (String.unsafe_get s after_u) <> 0x5C
           || Char.code (String.unsafe_get s (after_u + 1)) <> 0x75
        then Error.fail Unpaired_surrogate ~offset:pos;
        let lo = parse_hex4 s ~pos:(after_u + 2) ~len in
        if lo < 0xDC00 || lo > 0xDFFF then Error.fail Unpaired_surrogate ~offset:after_u;
        after_u + 6)
      else if cp >= 0xDC00 && cp <= 0xDFFF
      then Error.fail Unpaired_surrogate ~offset:pos
      else after_u
    | _ -> Error.fail Invalid_escape ~offset:pos
  ;;

  (* Baseline-SSE2 16B scan for '"', '\\', or control byte (< 0x20). Yes, JSON picked
     UTF-16 escapes inside UTF-8 in 2001 and we're still paying rent. *)
  let[@zero_alloc] rec scan_loop
    (s : string)
    (len : int)
    (open_quote : int)
    (i : int)
    (has_esc : bool)
    : #(int * bool)
    =
    if i + 16 <= len
    then (
      let v = V16.String.unsafe_get s ~byte:i in
      let q = V16.equal v (V16.const1 #0x22s) in
      let bs = V16.equal v (V16.const1 #0x5Cs) in
      let ctrl = V16.equal (V16.sub_saturating_unsigned v (V16.const1 #0x1Fs)) V16.zero in
      let m = V16.movemask (V16.( lor ) (V16.( lor ) q bs) ctrl) in
      if I64u.equal m #0L
      then scan_loop s len open_quote (i + 16) has_esc
      else (
        let pos = i + I64u.to_int (Tz.count_trailing_zeros m) in
        let c = Char.code (String.unsafe_get s pos) in
        if c = 0x22
        then #(pos, has_esc)
        else if c = 0x5C
        then (
          let next_i = validate_escape s ~pos ~len in
          scan_loop s len open_quote next_i true)
        else (
          match Error.fail_never Unescaped_control_char ~offset:pos with
          | _ -> .)))
    else if i >= len
    then (
      match Error.fail_never Unclosed_string ~offset:open_quote with
      | _ -> .)
    else (
      let c = Char.code (String.unsafe_get s i) in
      if c = 0x22
      then #(i, has_esc)
      else if c = 0x5C
      then (
        let next_i = validate_escape s ~pos:i ~len in
        scan_loop s len open_quote next_i true)
      else if c < 0x20
      then (
        match Error.fail_never Unescaped_control_char ~offset:i with
        | _ -> .)
      else scan_loop s len open_quote (i + 1) has_esc)
  ;;

  let[@zero_alloc] scan_and_validate (s : string) ~(open_quote : int) : #(int * bool) =
    scan_loop s (String.length s) open_quote (open_quote + 1) false
  ;;

  let[@inline always] [@zero_alloc] encode_utf8_bytes
    (buf : bytes)
    ~(pos : int)
    (cp : int)
    : int
    =
    if cp < 0x80
    then (
      Bytes.unsafe_set buf pos (Char.unsafe_chr cp);
      pos + 1)
    else if cp < 0x800
    then (
      Bytes.unsafe_set buf pos (Char.unsafe_chr (0xC0 lor (cp lsr 6)));
      Bytes.unsafe_set buf (pos + 1) (Char.unsafe_chr (0x80 lor (cp land 0x3F)));
      pos + 2)
    else if cp < 0x10000
    then (
      Bytes.unsafe_set buf pos (Char.unsafe_chr (0xE0 lor (cp lsr 12)));
      Bytes.unsafe_set buf (pos + 1) (Char.unsafe_chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Bytes.unsafe_set buf (pos + 2) (Char.unsafe_chr (0x80 lor (cp land 0x3F)));
      pos + 3)
    else (
      Bytes.unsafe_set buf pos (Char.unsafe_chr (0xF0 lor (cp lsr 18)));
      Bytes.unsafe_set buf (pos + 1) (Char.unsafe_chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Bytes.unsafe_set buf (pos + 2) (Char.unsafe_chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Bytes.unsafe_set buf (pos + 3) (Char.unsafe_chr (0x80 lor (cp land 0x3F)));
      pos + 4)
  ;;

  let[@inline always] [@zero_alloc] match_utf8_cp
    (target : string)
    ~(tlen : int)
    ~(ti : int)
    (cp : int)
    : int
    =
    if cp < 0x80
    then if ti < tlen && Char.code (String.unsafe_get target ti) = cp then ti + 1 else -1
    else if cp < 0x800
    then
      if ti + 2 <= tlen
         && Char.code (String.unsafe_get target ti) = 0xC0 lor (cp lsr 6)
         && Char.code (String.unsafe_get target (ti + 1)) = 0x80 lor (cp land 0x3F)
      then ti + 2
      else -1
    else if cp < 0x10000
    then
      if ti + 3 <= tlen
         && Char.code (String.unsafe_get target ti) = 0xE0 lor (cp lsr 12)
         && Char.code (String.unsafe_get target (ti + 1)) = 0x80 lor ((cp lsr 6) land 0x3F)
         && Char.code (String.unsafe_get target (ti + 2)) = 0x80 lor (cp land 0x3F)
      then ti + 3
      else -1
    else if ti + 4 <= tlen
            && Char.code (String.unsafe_get target ti) = 0xF0 lor (cp lsr 18)
            && Char.code (String.unsafe_get target (ti + 1))
               = 0x80 lor ((cp lsr 12) land 0x3F)
            && Char.code (String.unsafe_get target (ti + 2))
               = 0x80 lor ((cp lsr 6) land 0x3F)
            && Char.code (String.unsafe_get target (ti + 3)) = 0x80 lor (cp land 0x3F)
    then ti + 4
    else -1
  ;;

  let[@zero_alloc] rec equal_loop
    (s : string)
    (len : int)
    (open_quote : int)
    (target : string)
    (tlen : int)
    (i : int)
    (ti : int)
    : bool
    =
    if i >= len
    then Error.fail Unclosed_string ~offset:open_quote
    else (
      let c = Char.code (String.unsafe_get s i) in
      if c = 0x22
      then ti = tlen
      else if c = 0x5C
      then (
        let next = i + 1 in
        if next >= len then Error.fail Unclosed_string ~offset:i;
        let #(cp, after) =
          match String.unsafe_get s next with
          | '"' -> #(0x22, next + 1)
          | '\\' -> #(0x5C, next + 1)
          | '/' -> #(0x2F, next + 1)
          | 'b' -> #(0x08, next + 1)
          | 'f' -> #(0x0C, next + 1)
          | 'n' -> #(0x0A, next + 1)
          | 'r' -> #(0x0D, next + 1)
          | 't' -> #(0x09, next + 1)
          | 'u' ->
            let hi = parse_hex4 s ~pos:(next + 1) ~len in
            let after_u = next + 5 in
            if hi >= 0xD800 && hi <= 0xDBFF
            then (
              if after_u + 6 > len
                 || Char.code (String.unsafe_get s after_u) <> 0x5C
                 || Char.code (String.unsafe_get s (after_u + 1)) <> 0x75
              then Error.fail Unpaired_surrogate ~offset:i;
              let lo = parse_hex4 s ~pos:(after_u + 2) ~len in
              if lo < 0xDC00 || lo > 0xDFFF
              then Error.fail Unpaired_surrogate ~offset:after_u;
              let combined = 0x10000 + ((hi - 0xD800) lsl 10) + (lo - 0xDC00) in
              #(combined, after_u + 6))
            else if hi >= 0xDC00 && hi <= 0xDFFF
            then (
              match Error.fail_never Unpaired_surrogate ~offset:i with
              | _ -> .)
            else #(hi, after_u)
          | _ ->
            (match Error.fail_never Invalid_escape ~offset:i with
             | _ -> .)
        in
        let next_ti = match_utf8_cp target ~tlen ~ti cp in
        if next_ti < 0
        then false
        else equal_loop s len open_quote target tlen after next_ti)
      else if c < 0x20
      then Error.fail Unescaped_control_char ~offset:i
      else if ti >= tlen || Char.code (String.unsafe_get target ti) <> c
      then false
      else equal_loop s len open_quote target tlen (i + 1) (ti + 1))
  ;;

  let[@zero_alloc] equal_string (s : string) ~(open_quote : int) ~(target : string) : bool
    =
    equal_loop
      s
      (String.length s)
      open_quote
      target
      (String.length target)
      (open_quote + 1)
      0
  ;;

  let[@zero_alloc] rec mem_eq_no_quote
    (s : string)
    (target : string)
    (si : int)
    (ti : int)
    (tlen : int)
    : bool
    =
    if ti >= tlen
    then true
    else (
      let c = Char.code (String.unsafe_get s si) in
      if c <> 0x22 && c = Char.code (String.unsafe_get target ti)
      then mem_eq_no_quote s target (si + 1) (ti + 1) tlen
      else false)
  ;;

  let[@inline always] [@zero_alloc] equal_unescaped
    (s : string)
    ~(open_quote : int)
    ~(target : string)
    : bool
    =
    let tlen = String.length target in
    let close_idx = open_quote + 1 + tlen in
    close_idx < String.length s
    && Char.code (String.unsafe_get s close_idx) = 0x22
    && mem_eq_no_quote s target (open_quote + 1) 0 tlen
  ;;

  let[@inline] decode_unescaped (s : string) ~(open_quote : int) : string =
    let start = open_quote + 1 in
    let close_quote = String.index_from s start '"' in
    String.sub s start (close_quote - start)
  ;;

  let rec decode_escaped_loop (s : string) (len : int) (dst : bytes) (i : int) (wi : int)
    : int
    =
    if i >= len
    then wi
    else (
      let c = Char.code (String.unsafe_get s i) in
      if c = 0x5C
      then (
        let next = i + 1 in
        match String.unsafe_get s next with
        | '"' ->
          Bytes.unsafe_set dst wi '"';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | '\\' ->
          Bytes.unsafe_set dst wi '\\';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | '/' ->
          Bytes.unsafe_set dst wi '/';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 'b' ->
          Bytes.unsafe_set dst wi '\b';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 'f' ->
          Bytes.unsafe_set dst wi '\012';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 'n' ->
          Bytes.unsafe_set dst wi '\n';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 'r' ->
          Bytes.unsafe_set dst wi '\r';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 't' ->
          Bytes.unsafe_set dst wi '\t';
          decode_escaped_loop s len dst (next + 1) (wi + 1)
        | 'u' ->
          let hi = parse_hex4 s ~pos:(next + 1) ~len in
          let after_u = next + 5 in
          if hi >= 0xD800 && hi <= 0xDBFF
          then (
            if after_u + 6 > len
               || Char.code (String.unsafe_get s after_u) <> 0x5C
               || Char.code (String.unsafe_get s (after_u + 1)) <> 0x75
            then Error.fail Unpaired_surrogate ~offset:i;
            let lo = parse_hex4 s ~pos:(after_u + 2) ~len in
            if lo < 0xDC00 || lo > 0xDFFF
            then Error.fail Unpaired_surrogate ~offset:after_u;
            let combined = 0x10000 + ((hi - 0xD800) lsl 10) + (lo - 0xDC00) in
            let wi' = encode_utf8_bytes dst ~pos:wi combined in
            decode_escaped_loop s len dst (after_u + 6) wi')
          else if hi >= 0xDC00 && hi <= 0xDFFF
          then Error.fail Unpaired_surrogate ~offset:i
          else (
            let wi' = encode_utf8_bytes dst ~pos:wi hi in
            decode_escaped_loop s len dst after_u wi')
        | _ -> Error.fail Invalid_escape ~offset:i)
      else (
        Bytes.unsafe_set dst wi (Char.unsafe_chr c);
        decode_escaped_loop s len dst (i + 1) (wi + 1)))
  ;;

  let decode_to_string (s : string) ~(open_quote : int) : string =
    let #(close_quote, has_esc) = scan_and_validate s ~open_quote in
    let start = open_quote + 1 in
    let raw_len = close_quote - start in
    if not has_esc
    then String.sub s start raw_len
    else (
      let buf = Bytes.create raw_len in
      let out_len = decode_escaped_loop s close_quote buf start 0 in
      if out_len = raw_len
      then Bytes.unsafe_to_string buf
      else Bytes.sub_string buf 0 out_len)
  ;;

  let decode_into_bytes (s : string) ~(open_quote : int) ~(dst : bytes ref) : int =
    let #(close_quote, has_esc) = scan_and_validate s ~open_quote in
    let start = open_quote + 1 in
    let raw_len = close_quote - start in
    if Bytes.length !dst < raw_len
    then dst := Bytes.create (Int.max raw_len (Bytes.length !dst * 2));
    if not has_esc
    then (
      Bytes.blit_string s start !dst 0 raw_len;
      raw_len)
    else decode_escaped_loop s close_quote !dst start 0
  ;;
end
