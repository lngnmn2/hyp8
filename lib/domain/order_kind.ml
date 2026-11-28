type t =
  | Market
  | Limit of
      { price : Price.t
      ; time_in_force : Time_in_force.t
      }

let equal left right =
  match left, right with
  | Market, Market -> true
  | Limit left, Limit right ->
    Price.equal left.price right.price
    && Time_in_force.equal left.time_in_force right.time_in_force
  | Market, Limit _ | Limit _, Market -> false
;;

let pp formatter = function
  | Market -> Format.fprintf formatter "market"
  | Limit { price; time_in_force } ->
    Format.fprintf formatter "limit %a %a" Price.pp price Time_in_force.pp time_in_force
;;
