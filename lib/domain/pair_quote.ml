type t =
  { pair : Market.t
  ; mid_price : Price.t
  ; quantity_precision : int
  }

type error = Invalid_size_precision

let create ~market ~mid ~size_decimals =
  match size_decimals with
  | precision when precision < 0 || precision > 6 -> Error Invalid_size_precision
  | precision -> Ok { pair = market; mid_price = mid; quantity_precision = precision }
;;

let market quote = quote.pair
let mid quote = quote.mid_price
let size_decimals quote = quote.quantity_precision

let equal left right =
  Market.equal left.pair right.pair
  && Price.equal left.mid_price right.mid_price
  && left.quantity_precision = right.quantity_precision
;;
