@@ portable

(** Zero-alloc on-demand streaming JSON cursor, validator, and NDJSON iterator. *)

module Kind : sig
  type t =
    | Object
    | Array
    | String
    | Number
    | Bool
    | Null

  val to_string : t -> string
end

type t

val with_doc : Scanner.t -> string -> f:(t @ local -> 'a) @ local -> 'a
val iter_ndjson : Scanner.t -> string -> f:(t @ local -> unit) @ local -> int

val fold_ndjson
  :  Scanner.t
  -> string
  -> init:'a
  -> f:('a -> t @ local -> 'a) @ local
  -> 'a

val parse_exn : Scanner.t -> string -> t
val validate_exn : Scanner.t -> string -> unit
val validate : Scanner.t -> string -> (unit, Error.t) result
val finish_exn : t @ local -> unit [@@zero_alloc]
val input : t @ local -> string [@@zero_alloc]
val current_offset : t @ local -> int [@@zero_alloc]
val peek_kind : t @ local -> Kind.t [@@zero_alloc]
val get_bool : t @ local -> bool [@@zero_alloc]
val get_null : t @ local -> unit [@@zero_alloc]
val get_int64_u : t @ local -> int64_u [@@zero_alloc]
val get_int : t @ local -> int [@@zero_alloc]
val get_float_u : t @ local -> float#
val get_number_dom : t @ local -> Scalar.Number.parsed
val get_raw_string_slice : t @ local -> #(int * int * bool) [@@zero_alloc]
val get_string_into_scratch : t @ local -> #(bytes * int)
val get_string : t @ local -> string
val string_equal : t @ local -> string -> bool [@@zero_alloc]
val key_equal : t @ local -> key_open_quote:int -> target:string -> bool [@@zero_alloc]
val decode_key : t @ local -> key_open_quote:int -> string
val skip_value : t @ local -> unit [@@zero_alloc]
val iter_array : t @ local -> f:(t @ local -> unit) @ local -> unit
val iter_object : t @ local -> f:(key_open_quote:int -> t @ local -> unit) @ local -> unit
val find_field : t @ local -> key:string -> bool [@@zero_alloc]
val finish_object : t @ local -> unit [@@zero_alloc]
