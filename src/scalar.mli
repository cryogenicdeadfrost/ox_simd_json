@@ portable

(** RFC 8259 scalar decoders: strict unboxed numbers and SSE2 string scanning. *)

module Number : sig
  val validate : string -> pos:int -> int [@@zero_alloc]
  val parse_int64_u : string -> pos:int -> int64_u [@@zero_alloc]
  val parse_float_u : string -> pos:int -> float#

  type parsed =
    | Int64 of int64
    | Float of float

  val parse_dom : string -> pos:int -> parsed
end

module Str : sig
  val scan_and_validate : string -> open_quote:int -> #(int * bool) [@@zero_alloc]
  val equal_string : string -> open_quote:int -> target:string -> bool [@@zero_alloc]
  val equal_unescaped : string -> open_quote:int -> target:string -> bool [@@zero_alloc]
  val decode_unescaped : string -> open_quote:int -> string
  val decode_to_string : string -> open_quote:int -> string
  val decode_into_bytes : string -> open_quote:int -> dst:bytes ref -> int
end
