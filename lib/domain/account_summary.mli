(** A perpetual account's open positions. *)
type position

type t

val position : market:Market.t -> size:Decimal.t -> entry_price:Price.t option -> position
val market : position -> Market.t
val size : position -> Decimal.t
val entry_price : position -> Price.t option
val create : wallet:Wallet.t -> positions:position list -> t
val wallet : t -> Wallet.t
val positions : t -> position list
val equal : t -> t -> bool
