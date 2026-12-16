@@ portable

(** Pure-OxCaml SIMD-accelerated, zero-alloc RFC 8259 JSON parser. *)

module Error = Error
module Utf8 = Utf8
module Scanner = Scanner
module Scalar = Scalar
module Cursor = Cursor
module Value = Value

val validate_exn : ?scanner:Scanner.t -> string -> unit
val validate : ?scanner:Scanner.t -> string -> (unit, Error.t) result
val of_string_exn : ?scanner:Scanner.t -> string -> Value.t
val of_string : ?scanner:Scanner.t -> string -> (Value.t, Error.t) result
val to_string : Value.t -> string
