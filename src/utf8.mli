@@ portable

(** Strict RFC 3629 UTF-8 validation (Unicode Table 3-7, zero allocations). *)

val validate_range : string -> pos:int -> len:int -> unit [@@zero_alloc]
val step_non_ascii : string -> len:int -> int -> int [@@zero_alloc]
val validate_avx2 : string -> unit [@@zero_alloc]
val validate_sse : string -> unit [@@zero_alloc]
val validate_scalar : string -> unit [@@zero_alloc]
