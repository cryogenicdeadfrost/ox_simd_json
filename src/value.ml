[@@@ocaml.flambda_o3]

type t =
  | Null
  | Bool of bool
  | Int64 of int64
  | Float of float
  | String of string
  | Array of t list
  | Object of (string * t) list

let rec of_cursor_exn (d : Cursor.t @ local) : t =
  match Cursor.peek_kind d with
  | Null ->
    Cursor.get_null d;
    Null
  | Bool -> Bool (Cursor.get_bool d)
  | String -> String (Cursor.get_string d)
  | Number ->
    (match Cursor.get_number_dom d with
     | Int64 n -> Int64 n
     | Float f -> Float f)
  | Array ->
    let rev = ref [] in
    Cursor.iter_array d ~f:(fun elem -> rev := of_cursor_exn elem :: !rev);
    Array (List.rev !rev)
  | Object ->
    let rev = ref [] in
    Cursor.iter_object d ~f:(fun ~key_open_quote value_doc ->
      let key = Cursor.decode_key value_doc ~key_open_quote in
      let v = of_cursor_exn value_doc in
      rev := (key, v) :: !rev);
    Object (List.rev !rev)
;;

let of_string_exn ?scanner input =
  let s =
    match scanner with
    | Some s -> s
    | None -> Scanner.create ()
  in
  Cursor.with_doc s input ~f:of_cursor_exn
;;

let of_string ?scanner input =
  try Ok (of_string_exn ?scanner input) with
  | Error.Parse_error err -> Error err
;;

let write_escaped_string (buf : Buffer.t) (s : string) : unit =
  Buffer.add_char buf '"';
  let len = String.length s in
  let last = ref 0 in
  for i = 0 to len - 1 do
    let c = Char.code (String.unsafe_get s i) in
    if c < 0x20 || c = 0x22 || c = 0x5C
    then (
      if i > !last then Buffer.add_substring buf s !last (i - !last);
      (match c with
       | 0x22 -> Buffer.add_string buf "\\\""
       | 0x5C -> Buffer.add_string buf "\\\\"
       | 0x08 -> Buffer.add_string buf "\\b"
       | 0x0C -> Buffer.add_string buf "\\f"
       | 0x0A -> Buffer.add_string buf "\\n"
       | 0x0D -> Buffer.add_string buf "\\r"
       | 0x09 -> Buffer.add_string buf "\\t"
       | _ ->
         Buffer.add_string buf "\\u00";
         let hex = "0123456789abcdef" in
         Buffer.add_char buf hex.[c lsr 4];
         Buffer.add_char buf hex.[c land 0x0F]);
      last := i + 1)
  done;
  if len > !last then Buffer.add_substring buf s !last (len - !last);
  Buffer.add_char buf '"'
;;

let rec to_buffer (buf : Buffer.t) (v : t) : unit =
  match v with
  | Null -> Buffer.add_string buf "null"
  | Bool true -> Buffer.add_string buf "true"
  | Bool false -> Buffer.add_string buf "false"
  | Int64 n -> Buffer.add_string buf (Int64.to_string n)
  | Float f ->
    if not (Float.is_finite f)
    then Buffer.add_string buf "null"
    else Buffer.add_string buf (Printf.sprintf "%.17g" f)
  | String s -> write_escaped_string buf s
  | Array xs ->
    Buffer.add_char buf '[';
    let first = ref true in
    List.iter
      (fun x ->
        if not !first then Buffer.add_char buf ',';
        first := false;
        to_buffer buf x)
      xs;
    Buffer.add_char buf ']'
  | Object kvs ->
    Buffer.add_char buf '{';
    let first = ref true in
    List.iter
      (fun (k, x) ->
        if not !first then Buffer.add_char buf ',';
        first := false;
        write_escaped_string buf k;
        Buffer.add_char buf ':';
        to_buffer buf x)
      kvs;
    Buffer.add_char buf '}'
;;

let to_string v =
  let buf = Buffer.create 128 in
  to_buffer buf v;
  Buffer.contents buf
;;

let rec equal a b =
  match a, b with
  | Null, Null -> true
  | Bool x, Bool y -> Bool.equal x y
  | Int64 x, Int64 y -> Int64.equal x y
  | Float x, Float y -> Float.equal x y
  | String x, String y -> String.equal x y
  | Array xs, Array ys -> List.equal equal xs ys
  | Object xs, Object ys ->
    List.equal (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && equal v1 v2) xs ys
  | _, _ -> false
;;
