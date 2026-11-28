type t = Decimal.t

type error =
  | Decimal_error of Decimal.error
  | Not_positive

let of_string text =
  match Decimal.of_string text with
  | Error error -> Error (Decimal_error error)
  | Ok decimal ->
    (match Decimal.sign decimal with
     | Decimal.Positive -> Ok decimal
     | Decimal.Negative | Decimal.Zero -> Error Not_positive)
;;

let to_string = Decimal.to_string
let compare = Decimal.compare
let equal = Decimal.equal
let pp = Decimal.pp
