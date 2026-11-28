(** Hyperliquid's two supported REST environments. *)
type t =
  | Mainnet
  | Testnet

val api_url : t -> string
val chain_name : t -> string
val signature_chain_id : t -> string
