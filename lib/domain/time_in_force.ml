type t =
  | Gtc
  | Ioc
  | Alo

type error = Invalid_word

let of_string = function
  | "gtc" -> Ok Gtc
  | "ioc" -> Ok Ioc
  | "alo" -> Ok Alo
  | _ -> Error Invalid_word
;;

let to_string = function
  | Gtc -> "gtc"
  | Ioc -> "ioc"
  | Alo -> "alo"
;;

let equal left right =
  match left, right with
  | Gtc, Gtc | Ioc, Ioc | Alo, Alo -> true
  | _ -> false
;;

let pp formatter time_in_force = Format.fprintf formatter "%s" (to_string time_in_force)
