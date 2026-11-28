type t =
  { market : Market.t
  ; side : Side.t
  ; quantity : Quantity.t
  ; kind : Order_kind.t
  ; position_effect : Position_effect.t
  }

let create ~market ~side ~quantity ~kind ~position_effect =
  { market; side; quantity; kind; position_effect }
;;

let market order = order.market
let side order = order.side
let quantity order = order.quantity
let kind order = order.kind
let position_effect order = order.position_effect

let equal left right =
  Market.equal left.market right.market
  && Side.equal left.side right.side
  && Quantity.equal left.quantity right.quantity
  && Order_kind.equal left.kind right.kind
  && Position_effect.equal left.position_effect right.position_effect
;;

let pp formatter order =
  Format.fprintf
    formatter
    "%a %a %a %a%a"
    Side.pp
    order.side
    Quantity.pp
    order.quantity
    Market.pp
    order.market
    Order_kind.pp
    order.kind
    Position_effect.pp
    order.position_effect
;;
