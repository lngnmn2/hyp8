type t =
  { r_value : string
  ; s_value : string
  ; v_value : int
  }

type error =
  | Invalid_r
  | Invalid_s
  | Invalid_v

let is_hex_component value =
  String.length value >= 3
  && String.length value <= 66
  && String.sub value 0 2 = "0x"
  &&
  let rec loop index =
    match index >= String.length value with
    | true -> true
    | false ->
      let character = String.get value index in
      (match character with
       | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> loop (index + 1)
       | _ -> false)
  in
  loop 2
;;

let create ~r ~s ~v =
  match is_hex_component r, is_hex_component s, v = 27 || v = 28 with
  | false, _, _ -> Error Invalid_r
  | _, false, _ -> Error Invalid_s
  | _, _, false -> Error Invalid_v
  | true, true, true -> Ok { r_value = r; s_value = s; v_value = v }
;;

let r signature = signature.r_value
let s signature = signature.s_value
let v signature = signature.v_value

let to_json signature =
  `Assoc
    [ "r", `String signature.r_value
    ; "s", `String signature.s_value
    ; "v", `Int signature.v_value
    ]
;;
