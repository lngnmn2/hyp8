type position =
  { position_market : Market.t
  ; signed_size : Decimal.t
  ; position_entry_price : Price.t option
  }

type t =
  { account_wallet : Wallet.t
  ; open_positions : position list
  }

let position ~market ~size ~entry_price =
  { position_market = market; signed_size = size; position_entry_price = entry_price }
;;

let market position = position.position_market
let size position = position.signed_size
let entry_price position = position.position_entry_price
let create ~wallet ~positions = { account_wallet = wallet; open_positions = positions }
let wallet summary = summary.account_wallet
let positions summary = summary.open_positions

let option_price_equal left right =
  match left, right with
  | None, None -> true
  | Some left, Some right -> Price.equal left right
  | None, Some _ | Some _, None -> false
;;

let position_equal left right =
  Market.equal left.position_market right.position_market
  && Decimal.equal left.signed_size right.signed_size
  && option_price_equal left.position_entry_price right.position_entry_price
;;

let rec positions_equal left right =
  match left, right with
  | [], [] -> true
  | left :: left_tail, right :: right_tail ->
    position_equal left right && positions_equal left_tail right_tail
  | [], _ :: _ | _ :: _, [] -> false
;;

let equal left right =
  Wallet.equal left.account_wallet right.account_wallet
  && positions_equal left.open_positions right.open_positions
;;
