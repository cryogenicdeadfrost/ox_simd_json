@@ portable

(** Optional allocating JSON DOM and RFC 8259 serializer. *)

type t =
  | Null
  | Bool of bool
  | Int64 of int64
  | Float of float
  | String of string
  | Array of t list
  | Object of (string * t) list

val of_cursor_exn : Cursor.t @ local -> t
val of_string_exn : ?scanner:Scanner.t -> string -> t
val of_string : ?scanner:Scanner.t -> string -> (t, Error.t) result
val to_buffer : Buffer.t -> t -> unit
val to_string : t -> string
val equal : t -> t -> bool
