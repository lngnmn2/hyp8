type t = string

type error =
  | Empty
  | Contains_whitespace

let contains_whitespace text =
  let rec visit = function
    | [] -> false
    | (' ' | '\t' | '\n' | '\r' | '\011' | '\012') :: _ -> true
    | _ :: characters -> visit characters
  in
  visit (List.of_seq (String.to_seq text))
;;

let of_string name =
  match name with
  | "" -> Error Empty
  | _ ->
    (match contains_whitespace name with
     | true -> Error Contains_whitespace
     | false -> Ok name)
;;

let to_string market = market
let equal = String.equal
let pp formatter market = Format.fprintf formatter "%s" market
