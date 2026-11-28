type outcome =
  | Previewed
  | Submitted

type error =
  | Clock_unavailable
  | Signer_unavailable
  | Transport_unavailable
  | Market_data_unavailable
  | Unknown_market
  | Exchange_rejected
  | Invalid_exchange_response

module type S = sig
  val submit : Hl_domain.Order.t -> (outcome, error) result
end

let error_to_string = function
  | Clock_unavailable -> "The system clock is unavailable."
  | Signer_unavailable -> "The wallet signer is unavailable."
  | Transport_unavailable -> "The exchange transport is unavailable."
  | Market_data_unavailable -> "Market data is unavailable."
  | Unknown_market -> "The requested market is not in the exchange catalog."
  | Exchange_rejected -> "The exchange rejected the order."
  | Invalid_exchange_response -> "The exchange returned an unrecognized response."
;;
