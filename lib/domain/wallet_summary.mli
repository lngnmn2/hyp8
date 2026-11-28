(** A wallet's spot balances, as returned by the spot clearinghouse query. *)
type balance

type t

type error =
  | Empty_token
  | Negative_balance
  | Hold_exceeds_total

val balance : token:string -> total:Decimal.t -> hold:Decimal.t -> (balance, error) result
val token : balance -> string
val total : balance -> Decimal.t
val hold : balance -> Decimal.t
val create : wallet:Wallet.t -> balances:balance list -> t
val wallet : t -> Wallet.t
val balances : t -> balance list
val equal : t -> t -> bool
