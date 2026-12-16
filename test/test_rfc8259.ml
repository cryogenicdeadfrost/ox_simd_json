open Ox_simd_json
open Stdlib_upstream_compatible

let passed = ref 0
let check msg cond = if not cond then failwith ("TEST FAILED: " ^ msg) else incr passed

let check_valid_all_backends name s =
  List.iter
    (fun backend ->
      let sc = Scanner.create ~backend () in
      match Cursor.validate sc s with
      | Ok () -> incr passed
      | Error err ->
        failwith
          (Printf.sprintf
             "Expected valid [%s] (%s), got %s"
             (Scanner.Backend.to_string backend)
             name
             (Error.to_string ~input:s err)))
    [ Scanner.Backend.Avx2; Sse; Scalar ]
;;

let check_invalid_all_backends name s =
  List.iter
    (fun backend ->
      let sc = Scanner.create ~backend () in
      match Cursor.validate sc s with
      | Error _ -> incr passed
      | Ok () ->
        failwith
          (Printf.sprintf
             "Expected INVALID [%s] (%s), but accepted: %S"
             (Scanner.Backend.to_string backend)
             name
             s))
    [ Scanner.Backend.Avx2; Sse; Scalar ]
;;

let test_bits_oracle () =
  let ref_backslash (bs : int64) (prev_esc : bool) =
    let esc = ref 0L in
    let cur_esc = ref prev_esc in
    for bit = 0 to 63 do
      let is_bs = Int64.logand (Int64.shift_right_logical bs bit) 1L <> 0L in
      if !cur_esc
      then (
        esc := Int64.logor !esc (Int64.shift_left 1L bit);
        cur_esc := false)
      else if is_bs
      then cur_esc := true
    done;
    !esc, !cur_esc
  in
  let ref_prefix_xor (x : int64) =
    let out = ref 0L in
    let acc = ref 0L in
    for bit = 0 to 63 do
      let b = Int64.logand (Int64.shift_right_logical x bit) 1L in
      acc := Int64.logxor !acc b;
      if !acc <> 0L then out := Int64.logor !out (Int64.shift_left 1L bit)
    done;
    !out
  in
  let st = ref 0x9e3779b97f4a7c15L in
  let next_u64 () =
    let x = !st in
    let x = Int64.logxor x (Int64.shift_left x 13) in
    let x = Int64.logxor x (Int64.shift_right_logical x 7) in
    let x = Int64.logxor x (Int64.shift_left x 17) in
    st := x;
    x
  in
  let prev = ref false in
  for step = 1 to 100_000 do
    let bs =
      match step mod 5 with
      | 0 -> next_u64 ()
      | 1 -> Int64.logand (next_u64 ()) (next_u64 ())
      | 2 -> Int64.logor (next_u64 ()) 0xC000000000000000L
      | 3 -> Int64.logand (next_u64 ()) 0x000000000000000FL
      | _ -> Int64.logor (next_u64 ()) (next_u64 ())
    in
    let ref_esc, ref_next = ref_backslash bs !prev in
    let #(got_esc_u, got_next_u) =
      Scanner.Bits.backslash_escape_mask
        ~bs:(Int64_u.of_int64 bs)
        ~prev_escaped:(if !prev then #1L else #0L)
    in
    let got_esc = Int64_u.to_int64 got_esc_u in
    let got_next = Int64_u.to_int64 got_next_u <> 0L in
    let non_bs = Int64.lognot bs in
    if Int64.logand got_esc non_bs <> Int64.logand ref_esc non_bs || got_next <> ref_next
    then
      failwith
        (Printf.sprintf
           "backslash_escape_mask mismatch at step %d: bs=%016Lx prev=%b"
           step
           bs
           !prev);
    let q = next_u64 () in
    let got_px = Int64_u.to_int64 (Scanner.Bits.prefix_xor_u64 (Int64_u.of_int64 q)) in
    if got_px <> ref_prefix_xor q
    then failwith (Printf.sprintf "prefix_xor_u64 mismatch at step %d: q=%016Lx" step q);
    prev := ref_next
  done;
  incr passed
;;

let test_scanner_64byte_boundaries () =
  let pad64 = Bytes.make 64 ' ' in
  let payloads =
    [ {|{"a":"hello\"world\\","b":"\\\"escaped","c":[1,2,3.5e-2,true,false,null]}|}
    ; {|{"utf8":"héllo 🚀 𝄞 中","empty":"","bs":"\\\\\\\\"}|}
    ; {|[0,-0,1,-1,9223372036854775807,-9223372036854775808]|}
    ]
  in
  List.iter
    (fun body ->
      for prefix_len = 0 to 130 do
        let s = String.make prefix_len ' ' ^ body ^ String.make (prefix_len mod 17) ' ' in
        let cap = String.length s + 64 in
        let t_avx = Array.make cap 0 in
        let t_sse = Array.make cap 0 in
        let t_sca = Array.make cap 0 in
        let #(n_avx, e_avx) = Scanner.Avx2.index ~input:s ~tape:t_avx ~pad64 in
        let #(n_sse, e_sse) = Scanner.Sse.index ~input:s ~tape:t_sse ~pad64 in
        let #(n_sca, e_sca) = Scanner.Scalar.index ~input:s ~tape:t_sca in
        if n_avx <> n_sca || n_sse <> n_sca || e_avx <> e_sca || e_sse <> e_sca
        then
          failwith
            (Printf.sprintf
               "Scanner mismatch at shift %d: avx=(%d,%b) sse=(%d,%b) scalar=(%d,%b)"
               prefix_len
               n_avx
               e_avx
               n_sse
               e_sse
               n_sca
               e_sca);
        for k = 0 to n_sca - 1 do
          if t_avx.(k) <> t_sca.(k) || t_sse.(k) <> t_sca.(k)
          then
            failwith
              (Printf.sprintf
                 "Scanner tape[%d] mismatch at shift %d: avx=%d sse=%d scalar=%d"
                 k
                 prefix_len
                 t_avx.(k)
                 t_sse.(k)
                 t_sca.(k))
        done;
        incr passed
      done)
    payloads
;;

let test_rfc8259_vectors () =
  let valid_cases =
    [ "null", "null"
    ; "true", "true"
    ; "false", "false"
    ; "zero", "0"
    ; "neg_zero", "-0"
    ; "int64_max", "9223372036854775807"
    ; "int64_min", "-9223372036854775808"
    ; "huge_int_as_float", "99999999999999999999999999999999"
    ; "frac", "3.141592653589793"
    ; "exp_pos", "1e+20"
    ; "exp_neg", "1.5E-25"
    ; "exp_zero", "0e0"
    ; "empty_str", {|""|}
    ; "empty_arr", "[]"
    ; "empty_obj", "{}"
    ; "ws_around", " \t\r\n { \n \"k\" \t : \r\n [ 1 , true , null ] } \n "
    ; "all_escapes", {|"\"\\\/\b\f\n\r\t\u0000\u001f\u007f"|}
    ; "surrogate_rocket", {|"\uD83D\uDE80"|}
    ; "surrogate_clef", {|"\uD834\uDD1E"|}
    ; "utf8_234", "\"\xC2\xA2 \xE2\x82\xAC \xF0\x90\x8D\x88\""
    ; "nested_mixed", {|{"a":[{},{"b":[true,false,null,-0.0,1e-5]}]}|}
    ; "escaped_key", {|{"\u0070x":42.5}|}
    ; "long_ascii_str", "\"" ^ String.make 250 'x' ^ "\""
    ]
  in
  List.iter (fun (name, s) -> check_valid_all_backends name s) valid_cases;
  let invalid_cases =
    [ "empty", ""
    ; "only_ws", "   \t\r\n  "
    ; "utf8_bom", "\xEF\xBB\xBF{}"
    ; "leading_plus", "+1"
    ; "leading_zero", "01"
    ; "neg_leading_zero", "-01"
    ; "leading_dot", ".5"
    ; "trailing_dot", "1."
    ; "dot_exp", "1.e2"
    ; "bare_minus", "-"
    ; "bare_exp", "1e"
    ; "bare_exp_plus", "1e+"
    ; "bare_exp_minus", "1e-"
    ; "hex_num", "0x10"
    ; "underscore_num", "1_000"
    ; "nan", "NaN"
    ; "inf", "Infinity"
    ; "neg_inf", "-Infinity"
    ; "num_junk", "123abc"
    ; "double_dot", "1.2.3"
    ; "true_junk", "truex"
    ; "false_junk", "falsehood"
    ; "null_junk", "null0"
    ; "upper_true", "TRUE"
    ; "trailing_comma_arr", "[1,2,]"
    ; "trailing_comma_obj", {|{"a":1,}|}
    ; "leading_comma_arr", "[,1]"
    ; "double_comma", "[1,,2]"
    ; "missing_comma_arr", "[1 2]"
    ; "missing_comma_obj", {|{"a":1 "b":2}|}
    ; "missing_colon", {|{"a" 1}|}
    ; "non_string_key", "{1:2}"
    ; "unclosed_arr", "[1, 2"
    ; "unclosed_obj", {|{"a": 1|}
    ; "mismatched_delim", "[1}"
    ; "trailing_garbage_val", "123 456"
    ; "trailing_garbage_obj", "{} []"
    ; "trailing_backslash", {|""\|}
    ; "adjacent_strings", {|"a""b"|}
    ; "string_then_num", {|"a"123|}
    ; "unclosed_string", {|"hello|}
    ; "unclosed_escaped_quote", {|"hello\"|}
    ; "raw_nul_in_str", "\"a\x00b\""
    ; "raw_nl_in_str", "\"a\nb\""
    ; "raw_tab_in_str", "\"a\tb\""
    ; "raw_1f_in_str", "\"a\x1fb\""
    ; "raw_1f_past_32b", "\"" ^ String.make 40 'a' ^ "\x1fb\""
    ; "bad_escape_a", {|"\a"|}
    ; "bad_escape_x", {|"\x41"|}
    ; "short_u", {|"\u123"|}
    ; "bad_hex_u", {|"\u123G"|}
    ; "lone_high_surr", {|"\uD800"|}
    ; "lone_low_surr", {|"\uDC00"|}
    ; "reversed_surr", {|"\uDC00\uD800"|}
    ; "high_surr_then_ascii", {|"\uD800A"|}
    ; "high_surr_then_bmp", {|"\uD800\u0041"|}
    ; "utf8_overlong_2", "\"\xC0\x80\""
    ; "utf8_overlong_c1", "\"\xC1\xBF\""
    ; "utf8_overlong_3", "\"\xE0\x80\x80\""
    ; "utf8_overlong_3b", "\"\xE0\x9F\xBF\""
    ; "utf8_raw_surrogate_lo", "\"\xED\xA0\x80\""
    ; "utf8_raw_surrogate_hi", "\"\xED\xBF\xBF\""
    ; "utf8_overlong_4", "\"\xF0\x80\x80\x80\""
    ; "utf8_above_10ffff", "\"\xF4\x90\x80\x80\""
    ; "utf8_f5", "\"\xF5\x80\x80\x80\""
    ; "utf8_stray_cont", "\"\x80\""
    ; "utf8_trunc_2", "\"\xC2\""
    ; "utf8_trunc_3", "\"\xE2\x82\""
    ; "utf8_trunc_4", "\"\xF0\x90\x8D\""
    ; "utf8_trunc_64b_boundary", "\"" ^ String.make 62 'a' ^ "\xE2\x82\""
    ; "utf8_stray_at_64", "\"" ^ String.make 63 'a' ^ "\x80\""
    ; "deep_nesting", String.make 2000 '[' ^ String.make 2000 ']'
    ]
  in
  List.iter (fun (name, s) -> check_invalid_all_backends name s) invalid_cases
;;

let test_semantics_and_apis () =
  let sc = Scanner.create () in
  let rocket = Cursor.with_doc sc {|"\uD83D\uDE80"|} ~f:Cursor.get_string in
  check "surrogate pair U+1F680 rocket UTF-8" (String.equal rocket "\xF0\x9F\x9A\x80");
  let eq_rocket =
    Cursor.with_doc sc {|"\uD83D\uDE80"|} ~f:(fun d ->
      Cursor.string_equal d "\xF0\x9F\x9A\x80")
  in
  check "string_equal matches surrogate pair" eq_rocket;
  let scratch_ok =
    Cursor.with_doc sc {|"hi\nthere"|} ~f:(fun d ->
      let #(buf, n) = Cursor.get_string_into_scratch d in
      String.equal (Bytes.sub_string buf 0 n) "hi\nthere")
  in
  check "get_string_into_scratch decodes escapes" scratch_ok;
  let mn =
    Cursor.with_doc sc "-9223372036854775808" ~f:(fun d ->
      Int64_u.to_int64 (Cursor.get_int64_u d))
  in
  let mx =
    Cursor.with_doc sc "9223372036854775807" ~f:(fun d ->
      Int64_u.to_int64 (Cursor.get_int64_u d))
  in
  check "Int64.min_int exact" (Int64.equal mn Int64.min_int);
  check "Int64.max_int exact" (Int64.equal mx Int64.max_int);
  let overflowed =
    try
      Cursor.with_doc sc "9223372036854775808" ~f:(fun d ->
        let _ : int64_u = Cursor.get_int64_u d in
        ());
      false
    with
    | Error.Parse_error { kind = Number_overflow; _ } -> true
  in
  check "Int64 overflow rejected" overflowed;
  let neg0 =
    Cursor.with_doc sc "-0.0" ~f:(fun d -> Float_u.to_float (Cursor.get_float_u d))
  in
  check
    "-0.0 sign bit preserved"
    (Int64.equal (Int64.bits_of_float neg0) (Int64.bits_of_float (-0.0)));
  let big_dec = "1234567890123456789.125" in
  let got_f =
    Cursor.with_doc sc big_dec ~f:(fun d -> Float_u.to_float (Cursor.get_float_u d))
  in
  check
    "slow-path >15-digit float matches strtod bit-for-bit"
    (Int64.equal
       (Int64.bits_of_float got_f)
       (Int64.bits_of_float (Float.of_string big_dec)));
  List.iter
    (fun s ->
      let got =
        Cursor.with_doc sc s ~f:(fun d -> Float_u.to_float (Cursor.get_float_u d))
      in
      let exp = Float.of_string s in
      check
        ("exact float " ^ s)
        (Int64.equal (Int64.bits_of_float got) (Int64.bits_of_float exp)))
    [ "-0.000125"; "0.000000000125"; "0.0000000000000000000000001"; "-0.00000000" ];
  let bad_quote_match =
    Cursor.with_doc sc {|{"a":"b"}|} ~f:(fun d -> Cursor.find_field d ~key:{|a":"b|})
  in
  check "find_field target with embedded quote rejected" (not bad_quote_match);
  let escaped_key_px =
    Cursor.with_doc sc {|{"\u0070x":42.5}|} ~f:(fun d ->
      check "find_field escaped key" (Cursor.find_field d ~key:"px");
      let v = Float_u.to_float (Cursor.get_float_u d) in
      Cursor.finish_object d;
      v)
  in
  check "find_field decoded escaped key" (Float.equal escaped_key_px 42.5);
  let price =
    Cursor.with_doc
      sc
      {|{"sym":"AAPL","meta":{"x":[1,2]},"price":189.45,"qty":500}|}
      ~f:(fun d ->
        check "find_field price" (Cursor.find_field d ~key:"price");
        let v = Float_u.to_float (Cursor.get_float_u d) in
        Cursor.finish_object d;
        v)
  in
  check "find_field extracted exact float 189.45" (Float.equal price 189.45);
  let sample =
    {|{"k":"v\n\"\\","nums":[0,-0.0,42,-9223372036854775808,3.25],"ok":true,"n":null}|}
  in
  let v1 = Value.of_string_exn ~scanner:sc sample in
  let s2 = Value.to_string v1 in
  let v2 = Value.of_string_exn ~scanner:sc s2 in
  check "DOM roundtrip equal" (Value.equal v1 v2);
  let stream = "{\"id\":1}\n\n{\"id\":2}\r\n{\"id\":3}\n" in
  let sum =
    Cursor.fold_ndjson sc stream ~init:0 ~f:(fun acc d ->
      if Cursor.find_field d ~key:"id"
      then (
        let v = Cursor.get_int d in
        Cursor.finish_object d;
        acc + v)
      else acc)
  in
  check "NDJSON fold sum=6" (sum = 6)
;;

let () =
  test_bits_oracle ();
  test_scanner_64byte_boundaries ();
  test_rfc8259_vectors ();
  test_semantics_and_apis ();
  Printf.printf "[PASS] test_rfc8259: %d checks passed.\n%!" !passed
;;
