open Core
open Core_bench
open Ox_simd_json
open Stdlib_upstream_compatible

let make_orderbook levels =
  let buf = Buffer.create (levels * 60) in
  Buffer.add_string
    buf
    {|{"venue":"CME","sym":"ESH6","ts":1734260000123456,"seq":881234,"bids":[|};
  for i = 0 to levels - 1 do
    if i > 0 then Buffer.add_char buf ',';
    Printf.bprintf
      buf
      {|{"p":%d.%02d,"q":%d,"ord":%d}|}
      (5950 - (i / 4))
      (i * 25 mod 100)
      ((i * 7 mod 250) + 1)
      ((i mod 12) + 1)
  done;
  Buffer.add_string buf {|],"asks":[|};
  for i = 0 to levels - 1 do
    if i > 0 then Buffer.add_char buf ',';
    Printf.bprintf
      buf
      {|{"p":%d.%02d,"q":%d,"ord":%d}|}
      (5951 + (i / 4))
      (i * 25 mod 100)
      ((i * 11 mod 250) + 1)
      ((i mod 15) + 1)
  done;
  Buffer.add_string buf "]}";
  Buffer.contents buf
;;

let make_api_feed items =
  let buf = Buffer.create (items * 260) in
  Buffer.add_string buf {|{"status":"ok","next_cursor":"cur_9918273645","items":[|};
  for i = 0 to items - 1 do
    if i > 0 then Buffer.add_char buf ',';
    Printf.bprintf
      buf
      {|{"id":%d,"user":{"handle":"trader_%04d","verified":%b},"text":"fill confirmed on venue \"NY4\" at price 189.45\\nref=%d","tags":["low_latency","ocaml","simd"],"latency_us":%d.%02d,"active":true}|}
      (1_000_000 + i)
      i
      (i mod 2 = 0)
      i
      ((i mod 90) + 1)
      (i mod 100)
  done;
  Buffer.add_string buf "]}";
  Buffer.contents buf
;;

(* canada.json-style heavy floating-point GeoJSON polygon rings *)
let make_geojson_coords rings pts_per_ring =
  let buf = Buffer.create (rings * pts_per_ring * 24) in
  Buffer.add_string
    buf
    {|{"type":"FeatureCollection","features":[{"type":"Feature","geometry":{"type":"MultiPolygon","coordinates":[[|};
  for r = 0 to rings - 1 do
    if r > 0 then Buffer.add_string buf "],[";
    for i = 0 to pts_per_ring - 1 do
      if i > 0 then Buffer.add_char buf ',';
      let lon = -140.0 +. (Float.of_int (((r * 31) + i) mod 8000) *. 0.010123) in
      let lat = 41.5 +. (Float.of_int (((r * 17) + i) mod 4000) *. 0.010456) in
      Printf.bprintf buf "[%.6f,%.6f]" lon lat
    done
  done;
  Buffer.add_string buf {|]]}}]}|};
  Buffer.contents buf
;;

let make_ndjson_ticks lines =
  let buf = Buffer.create (lines * 84) in
  for i = 1 to lines do
    Printf.bprintf
      buf
      "{\"seq\":%d,\"sym\":\"NVDA\",\"px\":%d.%02d,\"qty\":%d,\"buy\":%b}\n"
      i
      (130 + (i mod 25))
      (i mod 100)
      ((i * 13 mod 500) + 1)
      (i mod 2 = 0)
  done;
  Buffer.contents buf
;;

let small_tick =
  {|{"seq":4491827,"ts":1734260000991234,"venue":"NASDAQ","sym":"AAPL","px":189.45,"qty":350,"buy":true,"flags":["IOC","POST_ONLY"]}|}
;;

type ob_state =
  { global_ slots : floatarray
  ; mutable qty : int
  }

let ox_orderbook_notional sc json (slots : floatarray) : float# =
  Stdlib.Float.Array.unsafe_set slots 0 0.0;
  let st = stack_ { slots; qty = 0 } in
  Cursor.with_doc sc json ~f:(fun d ->
    Cursor.iter_object d ~f:(fun ~key_open_quote v ->
      if Cursor.key_equal v ~key_open_quote ~target:"bids"
         || Cursor.key_equal v ~key_open_quote ~target:"asks"
      then (
        Cursor.iter_array v ~f:(fun lvl ->
          Stdlib.Float.Array.unsafe_set st.slots 1 0.0;
          st.qty <- 0;
          Cursor.iter_object lvl ~f:(fun ~key_open_quote:fk fv ->
            if Cursor.key_equal fv ~key_open_quote:fk ~target:"p"
            then
              Stdlib.Float.Array.unsafe_set
                st.slots
                1
                (Float_u.to_float (Cursor.get_float_u fv))
            else if Cursor.key_equal fv ~key_open_quote:fk ~target:"q"
            then st.qty <- Cursor.get_int fv
            else Cursor.skip_value fv);
          let cur = Float_u.of_float (Stdlib.Float.Array.unsafe_get st.slots 0) in
          let px = Float_u.of_float (Stdlib.Float.Array.unsafe_get st.slots 1) in
          let next = Float_u.add cur (Float_u.mul px (Float_u.of_int st.qty)) in
          Stdlib.Float.Array.unsafe_set st.slots 0 (Float_u.to_float next);
          ());
        ())
      else Cursor.skip_value v);
    ());
  Float_u.of_float (Stdlib.Float.Array.unsafe_get slots 0)
;;

let yojson_orderbook_notional json =
  let acc = ref 0.0 in
  match Yojson.Safe.from_string json with
  | `Assoc kvs ->
    List.iter kvs ~f:(fun (k, v) ->
      if String.equal k "bids" || String.equal k "asks"
      then (
        match v with
        | `List lvls ->
          List.iter lvls ~f:(function
            | `Assoc fields ->
              let px = ref 0.0 in
              let qty = ref 0 in
              List.iter fields ~f:(fun (fk, fv) ->
                if String.equal fk "p"
                then (
                  match fv with
                  | `Float f -> px := f
                  | `Int n -> px := Float.of_int n
                  | _ -> ())
                else if String.equal fk "q"
                then (
                  match fv with
                  | `Int n -> qty := n
                  | _ -> ()));
              acc := !acc +. (!px *. Float.of_int !qty)
            | _ -> ())
        | _ -> ()));
    !acc
  | _ -> 0.0
;;

let jsonm_drain json =
  let d = Jsonm.decoder (`String json) in
  let rec loop n =
    match Jsonm.decode d with
    | `Lexeme _ -> loop (n + 1)
    | `End -> n
    | `Error _ | `Await -> failwith "jsonm decode error"
  in
  loop 0
;;

let ox_geojson_sum_coords sc json (slots : floatarray) : float# =
  Stdlib.Float.Array.unsafe_set slots 0 0.0;
  let st = stack_ { slots; qty = 0 } in
  Cursor.with_doc sc json ~f:(fun d ->
    if Cursor.find_field d ~key:"features"
    then (
      Cursor.iter_array d ~f:(fun feat ->
        if Cursor.find_field feat ~key:"geometry"
        then (
          if Cursor.find_field feat ~key:"coordinates"
          then (
            Cursor.iter_array feat ~f:(fun ring ->
              Cursor.iter_array ring ~f:(fun pt ->
                Cursor.iter_array pt ~f:(fun coord ->
                  let cur = Float_u.of_float (Stdlib.Float.Array.unsafe_get st.slots 0) in
                  let next = Float_u.add cur (Cursor.get_float_u coord) in
                  Stdlib.Float.Array.unsafe_set st.slots 0 (Float_u.to_float next));
                ());
              ());
            Cursor.finish_object feat);
          Cursor.finish_object feat);
        ());
      Cursor.finish_object d);
    ());
  Float_u.of_float (Stdlib.Float.Array.unsafe_get slots 0)
;;

let jsonm_sum_floats json =
  let d = Jsonm.decoder (`String json) in
  let rec loop acc =
    match Jsonm.decode d with
    | `Lexeme (`Float f) -> loop (acc +. f)
    | `Lexeme _ -> loop acc
    | `End -> acc
    | `Error _ | `Await -> failwith "jsonm decode error"
  in
  loop 0.0
;;

let ox_ndjson_sum_qty sc stream =
  let total = ref 0 in
  let _ =
    Cursor.iter_ndjson sc stream ~f:(fun d ->
      if Cursor.find_field d ~key:"qty"
      then (
        total := !total + Cursor.get_int d;
        Cursor.finish_object d))
  in
  !total
;;

let yojson_ndjson_sum_qty stream =
  let total = ref 0 in
  List.iter (String.split_lines stream) ~f:(fun line ->
    if not (String.is_empty line)
    then (
      match Yojson.Safe.from_string line with
      | `Assoc fields ->
        List.iter fields ~f:(fun (k, v) ->
          if String.equal k "qty"
          then (
            match v with
            | `Int n -> total := !total + n
            | _ -> ()))
      | _ -> ()));
  !total
;;

let jsonaf_ndjson_sum_qty stream =
  let total = ref 0 in
  List.iter (String.split_lines stream) ~f:(fun line ->
    if not (String.is_empty line)
    then (
      match Jsonaf.of_string line with
      | `Object fields ->
        List.iter fields ~f:(fun (k, v) ->
          if String.equal k "qty"
          then (
            match v with
            | `Number s -> total := !total + Int.of_string s
            | _ -> ()))
      | _ -> ()));
  !total
;;

let jsonm_find_px json =
  let d = Jsonm.decoder (`String json) in
  let rec loop want_px =
    match Jsonm.decode d with
    | `Lexeme (`Name "px") -> loop true
    | `Lexeme (`Float f) when want_px -> f
    | `Lexeme _ -> loop false
    | `End -> Float.nan
    | `Error _ | `Await -> failwith "jsonm decode error"
  in
  loop false
;;

let jsont_parse_exn s =
  match Jsont_bytesrw.decode_string ~locs:false Jsont.json s with
  | Ok v -> v
  | Error msg -> failwith msg
;;

let () =
  let orderbook = make_orderbook 500 in
  let api_feed = make_api_feed 400 in
  let geojson = make_geojson_coords 30 100 in
  let ndjson = make_ndjson_ticks 2000 in
  Printf.printf
    "Payload sizes: orderbook=%d B, api_feed=%d B, geojson=%d B, ndjson=%d B, \
     small_tick=%d B\n\
     %!"
    (String.length orderbook)
    (String.length api_feed)
    (String.length geojson)
    (String.length ndjson)
    (String.length small_tick);
  let sc_avx = Scanner.create ~backend:Avx2 ~initial_capacity:250_000 () in
  let sc_sse = Scanner.create ~backend:Sse ~initial_capacity:250_000 () in
  let sc_sca = Scanner.create ~backend:Scalar ~initial_capacity:250_000 () in
  let slots = Stdlib.Float.Array.make 2 0.0 in
  let tape_only = Array.create ~len:250_000 0 in
  let pad64_only = Bytes.make 64 ' ' in
  let n_ox = Float_u.to_float (ox_orderbook_notional sc_avx orderbook slots) in
  let n_yj = yojson_orderbook_notional orderbook in
  assert (Float.(abs (n_ox - n_yj) < 1e-3));
  let g_ox = Float_u.to_float (ox_geojson_sum_coords sc_avx geojson slots) in
  let g_jm = jsonm_sum_floats geojson in
  assert (Float.(abs (g_ox - g_jm) < 1e-3));
  assert (ox_ndjson_sum_qty sc_avx ndjson = yojson_ndjson_sum_qty ndjson);
  assert (ox_ndjson_sum_qty sc_avx ndjson = jsonaf_ndjson_sum_qty ndjson);
  assert (Float.(abs (jsonm_find_px small_tick - 189.45) < 1e-9));
  Command_unix.run
    (Bench.make_command
       [ Bench.Test.create ~name:"orderbook_30KB / ox_avx2_scan" (fun () ->
           let #(n, _) =
             Scanner.Avx2.index ~input:orderbook ~tape:tape_only ~pad64:pad64_only
           in
           ignore (n : int))
       ; Bench.Test.create ~name:"orderbook_30KB / ox_avx2_validate" (fun () ->
           Cursor.validate_exn sc_avx orderbook)
       ; Bench.Test.create ~name:"orderbook_30KB / ox_avx2_cursor" (fun () ->
           let _ : float# = ox_orderbook_notional sc_avx orderbook slots in
           ())
       ; Bench.Test.create ~name:"orderbook_30KB / ox_sse_cursor" (fun () ->
           let _ : float# = ox_orderbook_notional sc_sse orderbook slots in
           ())
       ; Bench.Test.create ~name:"orderbook_30KB / ox_scalar_cursor" (fun () ->
           let _ : float# = ox_orderbook_notional sc_sca orderbook slots in
           ())
       ; Bench.Test.create ~name:"orderbook_30KB / ox_avx2_dom" (fun () ->
           ignore (Value.of_string_exn ~scanner:sc_avx orderbook : Value.t))
       ; Bench.Test.create ~name:"orderbook_30KB / jsonm_stream" (fun () ->
           ignore (jsonm_drain orderbook : int))
       ; Bench.Test.create ~name:"orderbook_30KB / yojson_notional" (fun () ->
           ignore (yojson_orderbook_notional orderbook : float))
       ; Bench.Test.create ~name:"orderbook_30KB / jsont_dom" (fun () ->
           ignore (jsont_parse_exn orderbook : Jsont.json))
       ; Bench.Test.create ~name:"orderbook_30KB / jsonaf_dom" (fun () ->
           ignore (Jsonaf.of_string orderbook : Jsonaf.t))
       ; Bench.Test.create ~name:"orderbook_30KB / ezjsonm_dom" (fun () ->
           ignore (Ezjsonm.from_string orderbook : Ezjsonm.t))
       ; Bench.Test.create ~name:"api_feed_80KB / ox_avx2_scan" (fun () ->
           let #(n, _) =
             Scanner.Avx2.index ~input:api_feed ~tape:tape_only ~pad64:pad64_only
           in
           ignore (n : int))
       ; Bench.Test.create ~name:"api_feed_80KB / ox_avx2_validate" (fun () ->
           Cursor.validate_exn sc_avx api_feed)
       ; Bench.Test.create ~name:"api_feed_80KB / ox_avx2_dom" (fun () ->
           ignore (Value.of_string_exn ~scanner:sc_avx api_feed : Value.t))
       ; Bench.Test.create ~name:"api_feed_80KB / jsonm_stream" (fun () ->
           ignore (jsonm_drain api_feed : int))
       ; Bench.Test.create ~name:"api_feed_80KB / yojson_dom" (fun () ->
           ignore (Yojson.Safe.from_string api_feed : Yojson.Safe.t))
       ; Bench.Test.create ~name:"api_feed_80KB / jsont_dom" (fun () ->
           ignore (jsont_parse_exn api_feed : Jsont.json))
       ; Bench.Test.create ~name:"api_feed_80KB / jsonaf_dom" (fun () ->
           ignore (Jsonaf.of_string api_feed : Jsonaf.t))
       ; Bench.Test.create ~name:"api_feed_80KB / ezjsonm_dom" (fun () ->
           ignore (Ezjsonm.from_string api_feed : Ezjsonm.t))
       ; Bench.Test.create ~name:"geojson_72KB / ox_avx2_sum_coords" (fun () ->
           let _ : float# = ox_geojson_sum_coords sc_avx geojson slots in
           ())
       ; Bench.Test.create ~name:"geojson_72KB / ox_avx2_dom" (fun () ->
           ignore (Value.of_string_exn ~scanner:sc_avx geojson : Value.t))
       ; Bench.Test.create ~name:"geojson_72KB / jsonm_sum_coords" (fun () ->
           ignore (jsonm_sum_floats geojson : float))
       ; Bench.Test.create ~name:"geojson_72KB / yojson_dom" (fun () ->
           ignore (Yojson.Safe.from_string geojson : Yojson.Safe.t))
       ; Bench.Test.create ~name:"geojson_72KB / jsont_dom" (fun () ->
           ignore (jsont_parse_exn geojson : Jsont.json))
       ; Bench.Test.create ~name:"geojson_72KB / jsonaf_dom" (fun () ->
           ignore (Jsonaf.of_string geojson : Jsonaf.t))
       ; Bench.Test.create ~name:"ndjson_117KB / ox_avx2_stream" (fun () ->
           ignore (ox_ndjson_sum_qty sc_avx ndjson : int))
       ; Bench.Test.create ~name:"ndjson_117KB / yojson_lines" (fun () ->
           ignore (yojson_ndjson_sum_qty ndjson : int))
       ; Bench.Test.create ~name:"ndjson_117KB / jsonaf_lines" (fun () ->
           ignore (jsonaf_ndjson_sum_qty ndjson : int))
       ; Bench.Test.create ~name:"small_tick_128B / ox_avx2_find_px" (fun () ->
           Cursor.with_doc sc_avx small_tick ~f:(fun d ->
             if Cursor.find_field d ~key:"px"
             then (
               let _ = Cursor.get_float_u d in
               Cursor.finish_object d)))
       ; Bench.Test.create ~name:"small_tick_128B / jsonm_find_px" (fun () ->
           ignore (jsonm_find_px small_tick : float))
       ; Bench.Test.create ~name:"small_tick_128B / yojson_dom" (fun () ->
           ignore (Yojson.Safe.from_string small_tick : Yojson.Safe.t))
       ; Bench.Test.create ~name:"small_tick_128B / jsont_dom" (fun () ->
           ignore (jsont_parse_exn small_tick : Jsont.json))
       ; Bench.Test.create ~name:"small_tick_128B / jsonaf_dom" (fun () ->
           ignore (Jsonaf.of_string small_tick : Jsonaf.t))
       ; Bench.Test.create ~name:"small_tick_128B / ezjsonm_dom" (fun () ->
           ignore (Ezjsonm.from_string small_tick : Ezjsonm.t))
       ])
;;
