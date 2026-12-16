# ox_simd_json (sorry for the shitty name tho)

> A pure OxCaml SIMD JSON parser built from Langdale & Lemire's `simdjson` paper, unboxed registers, and questionable life decisions.
> No custom C stubs. No minor-heap allocations on the path. No giant AST unless you actually ask for one. (noone asks for ts)
> Just OxCaml `5.4.0+ox`, `vpshufb`, `vpclmullqlqdq`, `tzcnt`, and a GC that finally gets to take the day off.

## Why?

Because every OCaml JSON parser I looked at either allocates a small country's GDP worth of heap blocks per document or chews bytes one at a time like it's early 90s.

OxCaml finally hands us `ocaml_simd` (real 256-bit AVX2 / 128-bit SSE4.2 + `pclmulqdq`), `local_` / `stack_` cursors, unboxed `int64_u` and `float#`, `@@ portable`, and compiler-enforced `[@zero_alloc]`. 

So I (in my retarded wisdom) wanted to see if you can actually pull `simdjson`-style bitmask-like parsing straight into pure OCaml without writing a single line of C (because if I touch another C segfault this week I am kms).

Turns out yes. The Stage 1 scanner hits **3.4 GB/s** in pure OCaml and `objdump` actually emits `vpshufb`, `vpclmullqlqdq`, `vpsubusb`, `vpmovmskb`, and `tzcnt` with zero `caml_alloc` in the loop. (paint me shocked!!!)

## Layout (`src/`, kept ts flat cause 20 nested folders ain't for everyone)

| File | What it actually does |
|---|---|
| `scanner.ml` | 64B AVX2 (`Int8x32`), 64B SSE4.2 (`Int8x16`), and a scalar fallback/oracle. Inline ASCII UTF-8 check, carry-propagating 64-bit backslash parity, 1-instruction `pclmulqdq` prefix XOR for string spans, `vpshufb` nibble LUTs, `vpsubusb` control-char check, and 4x-unrolled `tzcnt` offset extraction. |
| `utf8.ml` | Exact RFC 3629 UTF-8 validator (Unicode Table 3-7). Rejects overlongs, raw surrogates, > `U+10FFFF`, and truncated sequences straddling 64B chunk edges. |
| `scalar.ml` | Strict RFC 8259 numbers (negative-accumulating `int64_u` so `Int64.min_int` doesn't explode, Clinger's exact `float#` fast path with cold `strtod` fallback) + baseline-SSE2 16B string scanner and UTF-16 surrogate decoder. |
| `cursor.ml` | Stack-allocated `local_` cursor for zero-alloc field lookup, object/array walking, strict validation, and single-pass NDJSON streaming. |
| `value.ml` | Optional allocating DOM (`Value.t`) + RFC 8259 serializer for when you actually want a tree. |
| `error.ml` | Typed parse errors with exact byte offsets and lazy line/col lookup (not burning cycles anymore). |

## Benchmarks

Real numbers from `Core_bench` (`-quota 0.5`, `dune build --profile=release`) on an AMD Ryzen 9 Shitty CPU in my Laptop (`x86_64`, AVX2 + PCLMULQDQ + BMI2) under OxCaml `5.4.0+ox` (WSL2 Linux).

Tested head-to-head against the official OCaml JSON libraries from opam: `yojson`, `jsonaf` (Jane Street), `jsont` (with `~locs:false` so it's in its fastest mode), `jsonm` (streaming lexer), and `ezjsonm`.

### Orderbook LTwo snapshot (29,970 B, 500 bids + 500 asks)

| Benchmark | Time / Run | Throughput | Minor words | Major words |
|---|---:|---:|---:|---:|
| `ox_simd_json` AVX2 scan only | 15.2 us | 1,972 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 validate | 55.4 us | 541 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 cursor (sum p*q) | 76.6 us | 391 MB/s | 0* | 0 |
| `ox_simd_json` SSE4.2 cursor (sum p*q) | 77.3 us | 388 MB/s | 0* | 0 |
| `ox_simd_json` Scalar cursor (sum p*q) | 125.8 us | 238 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 DOM | 145.3 us | 206 MB/s | 61,097 w | 1,263 w |
| `yojson` (DOM + sum p*q) | 550.6 us | 54 MB/s | 57,163 w | 5,115 w |
| `jsont` (DOM, `locs:false`) | 618.3 us | 48 MB/s | 196,415 w | 6,307 w |
| `jsonm` (streaming drain) | 795.2 us | 38 MB/s | 377,191 w | 74 w |
| `jsonaf` (DOM) | 963.1 us | 31 MB/s | 741,600 w | 18,897 w |
| `ezjsonm` (DOM) | 1,022.6 us | 29 MB/s | 428,279 w | 9,251 w |

### Nested API feed with escaped strings (80501 B, 400 shitems)

| Benchmark | Time / Run | Throughput | Minor words | Major words |
|---|---:|---:|---:|---:|
| `ox_simd_json` AVX2 scan only | 23.6 us | 3,415 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 validate | 79.4 us | 1,014 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 DOM | 208.9 us | 385 MB/s | 69,640 w | 1,873 w |
| `jsont` (DOM, `locs:false`) | 734.4 us | 110 MB/s | 201,908 w | 7,454 w |
| `yojson` (DOM) | 770.0 us | 105 MB/s | 66,513 w | 11,898 w |
| `jsonaf` (DOM) | 1,451.5 us | 55 MB/s | 988,947 w | 27,793 w |
| `jsonm` (streaming drain) | 1,609.0 us | 50 MB/s | 794,724 w | 162 w |
| `ezjsonm` (DOM) | 2,019.9 us | 40 MB/s | 854,370 w | 20,799 w |

### GeoJSON float-heavy coords (`canada.json`lmao, 72,171 B, 6,000 float vals)

| Benchmark | Time / Run | Throughput | Minor words | Major words |
|---|---:|---:|---:|---:|
| `ox_simd_json` AVX2 cursor (sum floats) | 161.9 us | 446 MB/s | 0* | 0 |
| `ox_simd_json` AVX2 DOM | 247.8 us | 291 MB/s | 96,343 w | 2,746 w |
| `jsont` (DOM, `locs:false`) | 1,141.0 us | 63 MB/s | 220,192 w | 9,269 w |
| `jsonaf` (DOM) | 1,331.5 us | 54 MB/s | 981,340 w | 35,186 w |
| `yojson` (DOM) | 1,358.6 us | 53 MB/s | 111,440 w | 13,386 w |
| `jsonm` (streaming sum floats) | 1,963.7 us | 37 MB/s | 767,390 w | 178 w |

### NDJSON trade tick stream (117,461 B, 2,000 lines) this one hurt btw

| Benchmark | Time / Run | Throughput | Minor words | Major words |
|---|---:|---:|---:|---:|
| `ox_simd_json` AVX2 single-pass stream | 182.8 us | 642 MB/s | 0* | 0 |
| `yojson` (line-by-line) | 1,754.8 us | 67 MB/s | 311,956 w | 3,632 w |
| `jsonaf` (line-by-line) | 2,769.0 us | 42 MB/s | 2,463,983 w | 19,535 w |

### Single market tick lookup (128 B) easiest shit ever

| Benchmark | Time / Run | Throughput | Minor words | Major words |
|---|---:|---:|---:|---:|
| `ox_simd_json` AVX2 `find_field` | 162.9 ns | 786 MB/s | 0* | 0 |
| `jsont` (DOM, `locs:false`) | 1,399.4 ns | 91 MB/s | 536 w | 0.1 w |
| `yojson` (DOM) | 1,490.5 ns | 86 MB/s | 223 w | 0 |
| `jsonm` (streaming `find_px`) | 1,809.0 ns | 71 MB/s | 1,018 w | 0.2 w |
| `jsonaf` (DOM) | 2,187.5 ns | 59 MB/s | 2,218 w | 0.4 w |
| `ezjsonm` (DOM) | 3,063.2 ns | 42 MB/s | 1,695 w | 0.4 w |

*\*`Core_bench` adds 3.00w per run from its own wrapper. `test/test_zero_alloc.ml` calls `Gc.allocated_bytes ()` directly over 200x validate, 100x orderbook extraction, and 50x NDJSON streaming and asserts literally 0.0 bytes allocated across AVX2, SSE4.2, and Scalar.* (ts is magically)

## Quick usage (if you so choose to)

```ocaml
open Ox_simd_json
open Stdlib_upstream_compatible

(* Reuse one Scanner.t per domain/fiber so the tape doesn't reallocate *)
let scanner = Scanner.create ~backend:Avx2 ~initial_capacity:65_536 ()

(* Zero-alloc field extraction *)
let read_price json =
  Cursor.with_doc scanner json ~f:(fun d ->
    if Cursor.find_field d ~key:"px"
    then (
      let px = Float_u.to_float (Cursor.get_float_u d) in
      Cursor.finish_object d;
      Some px)
    else None)
;;

(* Zero-alloc strict RFC 8259 validation *)
let () = Cursor.validate_exn scanner {|{"sym":"AAPL","px":189.45}|}

(* Single-pass NDJSON streaming (one SIMD scan over the whole buffer) *)
let total_qty stream =
  Cursor.fold_ndjson scanner stream ~init:0 ~f:(fun acc d ->
    if Cursor.find_field d ~key:"qty"
    then (
      let q = Cursor.get_int d in
      Cursor.finish_object d;
      acc + q)
    else acc)
;;

(* Optional DOM + roundtrip serializer *)
let v = Value.of_string_exn ~scanner {|{"a":[1,2,3]}|}
let s = Value.to_string v
```

## Limits & honest problems

- Requires an OxCaml `5.4.0+ox` switch with `ocaml_simd` and `ocaml_intrinsics_kernel` (`x86_64` native). Default backend assumes AVX2 + PCLMULQDQ; pass `~backend:Sse` or `~backend:Scalar` if your CPU is from the shitbox era.
- Floats with > 15 significant digits or `|exp10| > 22` drop off Clinger's fast path into `Stdlib.float_of_string` (bit-exact, allocates one tiny substring). Might swap in Eisel-Lemire 128-bit later if I hate myself enough and if someone pays me to.
- Always benchmark with `--profile=release`. Dune's `dev` profile passes `-opaque`, which kills cross-module Flambda 2 inlining and makes you wonder why your `pclmulqdq` turned into an indirect call (ask me how I know autism).

## FAQ

**Q:** Why not just wrap C++ `simdjson` with Ctypes/C stubs?  
**A:** Because the entire point was proving OxCaml can do real SIMD + zero-alloc systems code natively without dragging a C++20 compiler into your dune build. (dumbass)

**Q:** Did you actually verify the bit-twiddling or just bullshit?  
**A:** `test_rfc8259` throws 100,000 random 64-bit masks at the backslash carry and `pclmulqdq` kernels against a dumb bit-by-bit oracle, shifts tricky payloads across 64-byte chunk boundaries `0..130` checking `AVX2 == SSE4.2 == Scalar`, runs 698 RFC 8259 checks, and `test_fuzz_diff` fuzzes 3,000 random nested docs against `yojson` (which already caught a real leading-fractional-zero bug on `-0.000125`). (how dare you question stranger on the internet man)

## Build & test

```bash
dune build --profile=release @all
dune runtest --profile=release
_build/default/bench/bench_json.exe -quota 1 -clear-columns time alloc
```

## License

MIT cause aint noone gives a shit nomore.
