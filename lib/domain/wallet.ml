type t = string

type error =
  | Invalid_length
  | Invalid_prefix
  | Invalid_hex

let is_hex = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false
;;

let of_string address =
  match String.length address with
  | 42 ->
    (match String.sub address 0 2 with
     | "0x" ->
       let rec valid index =
         match index with
         | position when position = String.length address -> true
         | position ->
           (match is_hex (String.get address position) with
            | true -> valid (position + 1)
            | false -> false)
       in
       (match valid 2 with
        | true -> Ok (String.lowercase_ascii address)
        | false -> Error Invalid_hex)
     | _ -> Error Invalid_prefix)
  | _ -> Error Invalid_length
;;

let to_string address = address
let equal left right = String.equal left right
