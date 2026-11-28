type error =
  | Unsupported_value of string
  | Integer_out_of_range

let error_to_string = function
  | Unsupported_value kind -> "unsupported MessagePack value: " ^ kind
  | Integer_out_of_range -> "MessagePack integer is outside the 64-bit range"
;;

let byte buffer value = Buffer.add_char buffer (Char.chr (value land 0xff))

let unsigned_be buffer value width =
  for index = width - 1 downto 0 do
    byte buffer (value lsr (8 * index))
  done
;;

let uint64_be buffer value =
  for index = 7 downto 0 do
    let shift = 8 * index in
    let byte_value =
      Int64.logand (Int64.shift_right_logical value shift) 0xffL |> Int64.to_int
    in
    byte buffer byte_value
  done
;;

let unsigned_maximum = Z.pred (Z.shift_left Z.one 64)
let signed_minimum = Z.neg (Z.shift_left Z.one 63)

let unsigned_z_be buffer value width =
  for index = width - 1 downto 0 do
    byte buffer (Z.extract value (8 * index) 8 |> Z.to_int)
  done
;;

let encode_integer buffer value =
  match Z.compare value signed_minimum < 0 || Z.compare value unsigned_maximum > 0 with
  | true -> Error Integer_out_of_range
  | false ->
    (match Z.sign value < 0 with
     | true when Z.compare value (Z.of_int (-32)) >= 0 ->
       byte buffer (Z.to_int value);
       Ok ()
     | true when Z.compare value (Z.of_int (-128)) >= 0 ->
       byte buffer 0xd0;
       unsigned_z_be buffer (Z.add value (Z.shift_left Z.one 8)) 1;
       Ok ()
     | true when Z.compare value (Z.of_int (-32768)) >= 0 ->
       byte buffer 0xd1;
       unsigned_z_be buffer (Z.add value (Z.shift_left Z.one 16)) 2;
       Ok ()
     | true when Z.compare value (Z.neg (Z.shift_left Z.one 31)) >= 0 ->
       byte buffer 0xd2;
       unsigned_z_be buffer (Z.add value (Z.shift_left Z.one 32)) 4;
       Ok ()
     | true ->
       byte buffer 0xd3;
       uint64_be buffer (Z.to_int64 value);
       Ok ()
     | false ->
       (match Z.compare value (Z.of_int 127) <= 0 with
        | true ->
          byte buffer (Z.to_int value);
          Ok ()
        | false when Z.compare value (Z.of_int 0xff) <= 0 ->
          byte buffer 0xcc;
          unsigned_z_be buffer value 1;
          Ok ()
        | false when Z.compare value (Z.of_int 0xffff) <= 0 ->
          byte buffer 0xcd;
          unsigned_z_be buffer value 2;
          Ok ()
        | false when Z.compare value (Z.of_string "4294967295") <= 0 ->
          byte buffer 0xce;
          unsigned_z_be buffer value 4;
          Ok ()
        | false ->
          byte buffer 0xcf;
          unsigned_z_be buffer value 8;
          Ok ()))
;;

let encode_string buffer value =
  let length = String.length value in
  (match length < 32 with
   | true -> byte buffer (0xa0 lor length)
   | false when length <= 0xff ->
     byte buffer 0xd9;
     byte buffer length
   | false when length <= 0xffff ->
     byte buffer 0xda;
     unsigned_be buffer length 2
   | false ->
     byte buffer 0xdb;
     unsigned_be buffer length 4);
  Buffer.add_string buffer value
;;

let encode_sequence_marker buffer length ~array =
  match array, length with
  | true, size when size < 16 -> byte buffer (0x90 lor size)
  | false, size when size < 16 -> byte buffer (0x80 lor size)
  | true, size when size <= 0xffff ->
    byte buffer 0xdc;
    unsigned_be buffer size 2
  | false, size when size <= 0xffff ->
    byte buffer 0xde;
    unsigned_be buffer size 2
  | true, size ->
    byte buffer 0xdd;
    unsigned_be buffer size 4
  | false, size ->
    byte buffer 0xdf;
    unsigned_be buffer size 4
;;

let encode_float buffer value =
  match Float.is_finite value with
  | false -> Error (Unsupported_value "non-finite float")
  | true ->
    byte buffer 0xcb;
    uint64_be buffer (Int64.bits_of_float value);
    Ok ()
;;

let rec encode_value buffer = function
  | `Null ->
    byte buffer 0xc0;
    Ok ()
  | `Bool false ->
    byte buffer 0xc2;
    Ok ()
  | `Bool true ->
    byte buffer 0xc3;
    Ok ()
  | `Int number -> encode_integer buffer (Z.of_int number)
  | `Intlit number ->
    (try encode_integer buffer (Z.of_string number) with
     | Invalid_argument _ -> Error (Unsupported_value "invalid integer literal"))
  | `Float number -> encode_float buffer number
  | `String value ->
    encode_string buffer value;
    Ok ()
  | `List values ->
    encode_sequence_marker buffer (List.length values) ~array:true;
    encode_values buffer values
  | `Tuple values ->
    encode_sequence_marker buffer (List.length values) ~array:true;
    encode_values buffer values
  | `Assoc fields ->
    encode_sequence_marker buffer (List.length fields) ~array:false;
    encode_fields buffer fields
  | `Variant _ -> Error (Unsupported_value "variant")

and encode_values buffer = function
  | [] -> Ok ()
  | value :: tail ->
    (match encode_value buffer value with
     | Error error -> Error error
     | Ok () -> encode_values buffer tail)

and encode_fields buffer = function
  | [] -> Ok ()
  | (key, value) :: tail ->
    encode_string buffer key;
    (match encode_value buffer value with
     | Error error -> Error error
     | Ok () -> encode_fields buffer tail)
;;

let encode value =
  let buffer = Buffer.create 256 in
  match encode_value buffer value with
  | Error error -> Error error
  | Ok () -> Ok (Bytes.of_string (Buffer.contents buffer))
;;
