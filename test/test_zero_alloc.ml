open Ox_simd_json
open Stdlib_upstream_compatible

let build_orderbook_json levels =
  let buf = Buffer.create (levels * 48) in
  Buffer.add_string buf {|{"sym":"BTC-USD","seq":90012345,"live":true,"bids":[|};
  for i = 0 to levels - 1 do
    if i > 0 then Buffer.add_char buf ',';
    Printf.bprintf buf {|{"p":%d.%02d,"q":%d}|} (64000 - i) (i mod 100) ((i + 1) * 10)
  done;
  Buffer.add_string buf "]}";
  Buffer.contents buf
;;

let build_ndjson_stream lines =
  let buf = Buffer.create (lines * 64) in
  for i = 1 to lines do
    Printf.bprintf
      buf
      "{\"id\":%d,\"px\":%d.25,\"qty\":%d,\"side\":\"BUY\"}\n"
      i
      (100 + (i mod 50))
      (i * 3)
  done;
  Buffer.contents buf
;;

type acc =
  { mutable qty : int
  ; global_ px_slot : floatarray
  }

let[@inline never] sum_orderbook_bids
  (sc : Scanner.t)
  (json : string)
  (px_slot : floatarray)
  : #(int64_u * float#)
  =
  Float.Array.unsafe_set px_slot 0 0.0;
  let acc = stack_ { qty = 0; px_slot } in
  Cursor.with_doc sc json ~f:(fun d ->
    Cursor.iter_object d ~f:(fun ~key_open_quote v ->
      if Cursor.key_equal v ~key_open_quote ~target:"bids"
      then (
        Cursor.iter_array v ~f:(fun level ->
          Cursor.iter_object level ~f:(fun ~key_open_quote:fk fv ->
            if Cursor.key_equal fv ~key_open_quote:fk ~target:"p"
            then (
              let cur = Float_u.of_float (Float.Array.unsafe_get acc.px_slot 0) in
              let added = Float_u.add cur (Cursor.get_float_u fv) in
              Float.Array.unsafe_set acc.px_slot 0 (Float_u.to_float added))
            else if Cursor.key_equal fv ~key_open_quote:fk ~target:"q"
            then acc.qty <- acc.qty + Cursor.get_int fv
            else Cursor.skip_value fv);
          ());
        ())
      else Cursor.skip_value v);
    ());
  #(Int64_u.of_int acc.qty, Float_u.of_float (Float.Array.unsafe_get px_slot 0))
;;

let measure_alloc_bytes (f : unit -> unit) : float =
  let b0 = Gc.allocated_bytes () in
  f ();
  let b1 = Gc.allocated_bytes () in
  let b2 = Gc.allocated_bytes () in
  b1 -. b0 -. (b2 -. b1)
;;

let () =
  let orderbook = build_orderbook_json 200 in
  let ndjson = build_ndjson_stream 300 in
  let px_slot = Float.Array.make 1 0.0 in
  List.iter
    (fun backend ->
      let sc = Scanner.create ~backend ~initial_capacity:(String.length ndjson + 64) () in
      Cursor.validate_exn sc orderbook;
      let alloc_validate =
        measure_alloc_bytes (fun () ->
          for _ = 1 to 200 do
            Cursor.validate_exn sc orderbook
          done)
      in
      if alloc_validate <> 0.0
      then
        failwith
          (Printf.sprintf
             "validate_exn [%s] allocated %.0f bytes over 200 runs!"
             (Scanner.Backend.to_string backend)
             alloc_validate);
      let #(q0, _) = sum_orderbook_bids sc orderbook px_slot in
      assert (Int64_u.to_int q0 = 200 * 201 / 2 * 10);
      let alloc_orderbook =
        measure_alloc_bytes (fun () ->
          for _ = 1 to 100 do
            let #(q, _) = sum_orderbook_bids sc orderbook px_slot in
            assert (Int64_u.to_int q = 200 * 201 / 2 * 10)
          done)
      in
      if alloc_orderbook <> 0.0
      then
        failwith
          (Printf.sprintf
             "sum_orderbook_bids [%s] allocated %.0f bytes over 100 runs!"
             (Scanner.Backend.to_string backend)
             alloc_orderbook);
      let alloc_ndjson =
        measure_alloc_bytes (fun () ->
          for _ = 1 to 50 do
            let n = Cursor.iter_ndjson sc ndjson ~f:Cursor.skip_value in
            assert (n = 300)
          done)
      in
      if alloc_ndjson <> 0.0
      then
        failwith
          (Printf.sprintf
             "iter_ndjson [%s] allocated %.0f bytes over 50 runs!"
             (Scanner.Backend.to_string backend)
             alloc_ndjson);
      Printf.printf
        "[PASS] zero-alloc [%s]: validate=0B, orderbook_extract=0B, ndjson_skip=0B\n%!"
        (Scanner.Backend.to_string backend))
    [ Scanner.Backend.Avx2; Sse; Scalar ]
;;
