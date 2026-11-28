(** A listed perpetual pair and its current mid price. *)
type t

type error = Invalid_size_precision

val create : market:Market.t -> mid:Price.t -> size_decimals:int -> (t, error) result
val market : t -> Market.t
val mid : t -> Price.t
val size_decimals : t -> int
val equal : t -> t -> bool
