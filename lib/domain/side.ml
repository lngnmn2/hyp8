type t =
  | Buy
  | Sell

type error = Invalid_word

let of_string = function
  | "buy" -> Ok Buy
  | "sell" -> Ok Sell
  | _ -> Error Invalid_word
;;

let to_string = function
  | Buy -> "buy"
  | Sell -> "sell"
;;

let equal left right =
  match left, right with
  | Buy, Buy | Sell, Sell -> true
  | _ -> false
;;

let pp formatter side = Format.fprintf formatter "%s" (to_string side)
