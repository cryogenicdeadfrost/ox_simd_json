module Error = Error
module Utf8 = Utf8
module Scanner = Scanner
module Scalar = Scalar
module Cursor = Cursor
module Value = Value

let validate_exn ?scanner input =
  let s =
    match scanner with
    | Some s -> s
    | None -> Scanner.create ()
  in
  Cursor.validate_exn s input
;;

let validate ?scanner input =
  try
    validate_exn ?scanner input;
    Ok ()
  with
  | Error.Parse_error err -> Error err
;;

let of_string_exn = Value.of_string_exn
let of_string = Value.of_string
let to_string = Value.to_string
