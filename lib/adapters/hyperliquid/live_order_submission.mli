(** Connect a validated domain order to the generic live exchange client. *)
module type Config = sig
  val network : Network.t
  val wallet_address : Hl_domain.Wallet.t
  val vault_address : string option
  val market_catalog : Exchange_action.market_catalog
end

module type Mid_prices = sig
  type error

  val mid_price : Hl_domain.Market.t -> (Hl_domain.Price.t, error) result
  val error_to_string : error -> string
end

module Make
    (Http : Http.S)
    (Signer : Signer.S)
    (Clock : Clock.S)
    (Config : Config)
    (Mid_prices : Mid_prices) : Hl_ports.Order_submission.S
