@@ portable

(** Structural JSON byte scanner and reusable workspace. *)

module Backend : sig
  type t =
    | Avx2
    | Sse
    | Scalar

  val to_string : t -> string
end

module Bits : sig
  val backslash_escape_mask : bs:int64_u -> prev_escaped:int64_u -> #(int64_u * int64_u)
  [@@zero_alloc]

  val prefix_xor_u64 : int64_u -> int64_u [@@zero_alloc]

  val extract_bits : tape:int array -> count:int -> base:int -> mask:int64_u -> int
  [@@zero_alloc]
end

module Avx2 : sig
  val index : input:string -> tape:int array -> pad64:bytes -> #(int * bool)
  [@@zero_alloc]
end

module Sse : sig
  val index : input:string -> tape:int array -> pad64:bytes -> #(int * bool)
  [@@zero_alloc]
end

module Scalar : sig
  val index : input:string -> tape:int array -> #(int * bool) [@@zero_alloc]
end

type t

val create : ?backend:Backend.t -> ?initial_capacity:int -> ?max_depth:int -> unit -> t
val backend : t -> Backend.t
val max_depth : t -> int

(**/**)

val scan : t -> string -> #(int array * int * bool)
val scratch : t -> bytes ref
