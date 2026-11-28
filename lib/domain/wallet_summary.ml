type balance =
  { token_name : string
  ; total_amount : Decimal.t
  ; held_amount : Decimal.t
  }

type t =
  { wallet_address : Wallet.t
  ; token_balances : balance list
  }

type error =
  | Empty_token
  | Negative_balance
  | Hold_exceeds_total

let balance ~token ~total ~hold =
  match token with
  | "" -> Error Empty_token
  | _ ->
    (match Decimal.sign total, Decimal.sign hold with
     | Decimal.Negative, _ | _, Decimal.Negative -> Error Negative_balance
     | (Decimal.Zero | Decimal.Positive), (Decimal.Zero | Decimal.Positive) ->
       (match Decimal.compare hold total with
        | comparison when comparison > 0 -> Error Hold_exceeds_total
        | _ -> Ok { token_name = token; total_amount = total; held_amount = hold }))
;;

let token balance = balance.token_name
let total balance = balance.total_amount
let hold balance = balance.held_amount
let create ~wallet ~balances = { wallet_address = wallet; token_balances = balances }
let wallet summary = summary.wallet_address
let balances summary = summary.token_balances

let balance_equal left right =
  String.equal left.token_name right.token_name
  && Decimal.equal left.total_amount right.total_amount
  && Decimal.equal left.held_amount right.held_amount
;;

let rec balances_equal left right =
  match left, right with
  | [], [] -> true
  | left :: left_tail, right :: right_tail ->
    balance_equal left right && balances_equal left_tail right_tail
  | [], _ :: _ | _ :: _, [] -> false
;;

let equal left right =
  Wallet.equal left.wallet_address right.wallet_address
  && balances_equal left.token_balances right.token_balances
;;
