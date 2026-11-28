(** A Hyperliquid account address. *)
type t

type error =
  | Invalid_length
  | Invalid_prefix
  | Invalid_hex

val of_string : string -> (t, error) result
val to_string : t -> string
val equal : t -> t -> bool
