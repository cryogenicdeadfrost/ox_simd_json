open Ox_simd_json

let rec yojson_to_value (y : Yojson.Safe.t) : Value.t =
  match y with
  | `Null -> Null
  | `Bool b -> Bool b
  | `Int n -> Int64 (Int64.of_int n)
  | `Intlit s ->
    (match Int64.of_string_opt s with
     | Some n -> Int64 n
     | None -> Float (Float.of_string s))
  | `Float f -> Float f
  | `String s -> String s
  | `List xs -> Array (List.map yojson_to_value xs)
  | `Assoc kvs -> Object (List.map (fun (k, v) -> k, yojson_to_value v) kvs)
  | `Tuple _ | `Variant _ -> failwith "unexpected Yojson extension"
;;

let rec value_approx_eq (a : Value.t) (b : Value.t) =
  match a, b with
  | Null, Null -> true
  | Bool x, Bool y -> Bool.equal x y
  | Int64 x, Int64 y -> Int64.equal x y
  | Float x, Float y -> (Float.is_nan x && Float.is_nan y) || Float.equal x y
  | Int64 x, Float y -> Float.equal (Int64.to_float x) y
  | Float x, Int64 y -> Float.equal x (Int64.to_float y)
  | String x, String y -> String.equal x y
  | Array xs, Array ys -> List.equal value_approx_eq xs ys
  | Object xs, Object ys ->
    List.equal
      (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && value_approx_eq v1 v2)
      xs
      ys
  | _, _ -> false
;;

let rng = Random.State.make [| 0x517cc1b7; 0x27220a95; 0xdeadbeef |]

let rand_ws buf =
  let ws = [| ""; " "; "  "; "\t"; "\n"; "\r\n"; " \t\n" |] in
  Buffer.add_string buf ws.(Random.State.int rng (Array.length ws))
;;

let rand_json_string buf =
  Buffer.add_char buf '"';
  let parts =
    [| "abc"
     ; "hello"
     ; "1234567890"
     ; {|\"|}
     ; {|\\|}
     ; {|\/|}
     ; {|\n\t\r\b\f|}
     ; {|\u0041|}
     ; {|\u00e9|}
     ; {|\u4e2d|}
     ; {|\uD83D\uDE80|}
     ; "caf\xC3\xA9"
     ; "\xE2\x82\xAC"
     ; "\xF0\x9F\x9A\x80"
     ; "price_usd"
     ; ""
    |]
  in
  let count = Random.State.int rng 6 in
  for _ = 1 to count do
    Buffer.add_string buf parts.(Random.State.int rng (Array.length parts))
  done;
  Buffer.add_char buf '"'
;;

let rand_number buf =
  match Random.State.int rng 10 with
  | 0 -> Buffer.add_string buf "0"
  | 1 -> Buffer.add_string buf "-0"
  | 2 -> Buffer.add_string buf (Int64.to_string (Random.State.int64 rng 1_000_000_000L))
  | 3 ->
    Buffer.add_string
      buf
      (Int64.to_string (Int64.neg (Random.State.int64 rng 1_000_000_000L)))
  | 4 -> Buffer.add_string buf "9223372036854775807"
  | 5 -> Buffer.add_string buf "-9223372036854775808"
  | 6 ->
    Printf.bprintf
      buf
      "%d.%04d"
      (Random.State.int rng 10000 - 5000)
      (Random.State.int rng 10000)
  | 7 ->
    Printf.bprintf
      buf
      "%d.%de%d"
      (Random.State.int rng 99 + 1)
      (Random.State.int rng 999)
      (Random.State.int rng 40 - 20)
  | 8 -> Buffer.add_string buf "1234567890123456789.5"
  | _ -> Buffer.add_string buf "-0.000125"
;;

let rec gen_json buf depth =
  rand_ws buf;
  let kind = if depth <= 0 then Random.State.int rng 5 else Random.State.int rng 8 in
  (match kind with
   | 0 -> Buffer.add_string buf "null"
   | 1 -> Buffer.add_string buf "true"
   | 2 -> Buffer.add_string buf "false"
   | 3 -> rand_number buf
   | 4 -> rand_json_string buf
   | 5 | 6 ->
     Buffer.add_char buf '[';
     let n = Random.State.int rng 5 in
     for i = 0 to n - 1 do
       if i > 0 then Buffer.add_char buf ',';
       gen_json buf (depth - 1)
     done;
     rand_ws buf;
     Buffer.add_char buf ']'
   | _ ->
     Buffer.add_char buf '{';
     let n = Random.State.int rng 5 in
     for i = 0 to n - 1 do
       if i > 0 then Buffer.add_char buf ',';
       rand_ws buf;
       rand_json_string buf;
       rand_ws buf;
       Buffer.add_char buf ':';
       gen_json buf (depth - 1)
     done;
     rand_ws buf;
     Buffer.add_char buf '}');
  rand_ws buf
;;

let () =
  let sc_avx = Scanner.create ~backend:Avx2 () in
  let sc_sse = Scanner.create ~backend:Sse () in
  let sc_sca = Scanner.create ~backend:Scalar () in
  let buf = Buffer.create 512 in
  for iter = 1 to 3000 do
    Buffer.clear buf;
    gen_json buf 4;
    let s = Buffer.contents buf in
    let y = yojson_to_value (Yojson.Safe.from_string s) in
    let v_avx = Value.of_string_exn ~scanner:sc_avx s in
    let v_sse = Value.of_string_exn ~scanner:sc_sse s in
    let v_sca = Value.of_string_exn ~scanner:sc_sca s in
    if not (Value.equal v_avx v_sse && Value.equal v_avx v_sca)
    then failwith (Printf.sprintf "iter %d: backend DOM mismatch on: %s" iter s);
    if not (value_approx_eq v_avx y)
    then failwith (Printf.sprintf "iter %d: Yojson mismatch on: %s" iter s)
  done;
  Printf.printf
    "[PASS] test_fuzz_diff: 3,000 random nested JSON docs match AVX2 == SSE4.2 == Scalar \
     == Yojson!\n\
     %!"
;;
