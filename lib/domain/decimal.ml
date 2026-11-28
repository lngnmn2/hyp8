type sign =
  | Negative
  | Zero
  | Positive

type t =
  { sign : sign
  ; digits : string
  ; scale : int
  }

type error =
  | Empty
  | Invalid_syntax

type rounding_error = Invalid_precision

let is_digit = function
  | '0' .. '9' -> true
  | _ -> false
;;

let all_digits = function
  | [] -> false
  | character :: characters ->
    let rec continue = function
      | [] -> true
      | character :: characters ->
        (match is_digit character with
         | true -> continue characters
         | false -> false)
    in
    (match is_digit character with
     | true -> continue characters
     | false -> false)
;;

let strip_leading_zeroes digits =
  let length = String.length digits in
  let rec first_nonzero position =
    match position with
    | position when position >= length -> length
    | position ->
      (match String.get digits position with
       | '0' -> first_nonzero (position + 1)
       | _ -> position)
  in
  let start = first_nonzero 0 in
  String.sub digits start (length - start)
;;

let normalize sign digits scale =
  let digits = strip_leading_zeroes digits in
  match String.equal digits "" with
  | true -> { sign = Zero; digits = "0"; scale = 0 }
  | false ->
    let rec trim_fraction digits scale =
      match scale with
      | 0 -> digits, scale
      | _ ->
        let last = String.length digits - 1 in
        (match String.get digits last with
         | '0' -> trim_fraction (String.sub digits 0 last) (scale - 1)
         | _ -> digits, scale)
    in
    let digits, scale = trim_fraction digits scale in
    { sign; digits; scale }
;;

let parse_magnitude sign characters =
  let text = String.of_seq (List.to_seq characters) in
  match String.split_on_char '.' text with
  | [ whole ] ->
    let whole_characters = List.of_seq (String.to_seq whole) in
    (match all_digits whole_characters with
     | false -> Error Invalid_syntax
     | true -> Ok (normalize sign whole 0))
  | [ whole; fraction ] ->
    let whole_characters = List.of_seq (String.to_seq whole) in
    let fraction_characters = List.of_seq (String.to_seq fraction) in
    (match all_digits whole_characters, all_digits fraction_characters with
     | true, true -> Ok (normalize sign (whole ^ fraction) (String.length fraction))
     | false, _ | _, false -> Error Invalid_syntax)
  | _ -> Error Invalid_syntax
;;

let of_string source =
  match List.of_seq (String.to_seq source) with
  | [] -> Error Empty
  | '+' :: characters -> parse_magnitude Positive characters
  | '-' :: characters -> parse_magnitude Negative characters
  | characters -> parse_magnitude Positive characters
;;

let sign value = value.sign

let to_string value =
  let digits = value.digits in
  let length = String.length digits in
  let unsigned =
    match value.scale with
    | 0 -> digits
    | scale ->
      (match length - scale with
       | integral_length when integral_length > 0 ->
         String.sub digits 0 integral_length
         ^ "."
         ^ String.sub digits integral_length (length - integral_length)
       | _ -> "0." ^ String.make (scale - length) '0' ^ digits)
  in
  match value.sign with
  | Negative -> "-" ^ unsigned
  | Zero | Positive -> unsigned
;;

let compare_magnitude left right =
  let scale = max left.scale right.scale in
  let left_digits = left.digits ^ String.make (scale - left.scale) '0' in
  let right_digits = right.digits ^ String.make (scale - right.scale) '0' in
  match Int.compare (String.length left_digits) (String.length right_digits) with
  | 0 -> String.compare left_digits right_digits
  | ordering -> ordering
;;

let compare left right =
  match left.sign, right.sign with
  | Negative, Negative -> Int.neg (compare_magnitude left right)
  | Negative, (Zero | Positive) -> -1
  | Zero, Negative -> 1
  | Zero, Zero -> 0
  | Zero, Positive -> -1
  | Positive, Negative -> 1
  | Positive, Zero -> 1
  | Positive, Positive -> compare_magnitude left right
;;

let equal left right =
  match compare left right with
  | 0 -> true
  | _ -> false
;;

let signed_coefficient value =
  let coefficient = Z.of_string value.digits in
  match value.sign with
  | Negative -> Z.neg coefficient
  | Zero | Positive -> coefficient
;;

let power_of_ten exponent = Z.pow (Z.of_int 10) exponent

let of_coefficient coefficient scale =
  let sign =
    match Z.sign coefficient with
    | sign when sign < 0 -> Negative
    | 0 -> Zero
    | _ -> Positive
  in
  normalize sign (Z.to_string (Z.abs coefficient)) scale
;;

let add left right =
  let scale = max left.scale right.scale in
  let left_coefficient =
    Z.mul (signed_coefficient left) (power_of_ten (scale - left.scale))
  in
  let right_coefficient =
    Z.mul (signed_coefficient right) (power_of_ten (scale - right.scale))
  in
  of_coefficient (Z.add left_coefficient right_coefficient) scale
;;

let negate value =
  match value.sign with
  | Zero -> value
  | Negative -> { value with sign = Positive }
  | Positive -> { value with sign = Negative }
;;

let subtract left right = add left (negate right)

let multiply left right =
  of_coefficient
    (Z.mul (signed_coefficient left) (signed_coefficient right))
    (left.scale + right.scale)
;;

let abs = function
  | { sign = Negative; _ } as value -> { value with sign = Positive }
  | { sign = Zero | Positive; _ } as value -> value
;;

let round_quotient_ties_to_even numerator denominator =
  let quotient, remainder = Z.ediv_rem numerator denominator in
  let comparison = Z.compare (Z.mul (Z.of_int 2) remainder) denominator in
  match comparison with
  | comparison when comparison < 0 -> quotient
  | comparison when comparison > 0 -> Z.succ quotient
  | _ ->
    (match Z.testbit quotient 0 with
     | true -> Z.succ quotient
     | false -> quotient)
;;

let round_significant ~digits:significant_digits value =
  match significant_digits with
  | digits when digits <= 0 -> Error Invalid_precision
  | digits ->
    Ok
      (match value.sign with
       | Zero -> value
       | Negative | Positive ->
         let exponent = String.length value.digits - value.scale - 1 in
         let target_scale = digits - 1 - exponent in
         (match target_scale with
          | target_scale when target_scale >= value.scale -> value
          | _ ->
            let discarded_digits = value.scale - target_scale in
            let divisor = power_of_ten discarded_digits in
            let rounded =
              round_quotient_ties_to_even (Z.of_string value.digits) divisor
            in
            (match target_scale with
             | target_scale when target_scale >= 0 ->
               normalize value.sign (Z.to_string rounded) target_scale
             | _ ->
               normalize
                 value.sign
                 (Z.to_string (Z.mul rounded (power_of_ten (-target_scale))))
                 0)))
;;

let round_places ~places value =
  match places with
  | places when places < 0 -> Error Invalid_precision
  | places ->
    Ok
      (match places with
       | places when places >= value.scale -> value
       | _ ->
         let discarded_digits = value.scale - places in
         let divisor = power_of_ten discarded_digits in
         let rounded = round_quotient_ties_to_even (Z.of_string value.digits) divisor in
         normalize value.sign (Z.to_string rounded) places)
;;

let pp formatter value = Format.fprintf formatter "%s" (to_string value)
