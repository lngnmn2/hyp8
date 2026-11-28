type error =
  | Query_unavailable
  | Invalid_query_response
  | Market_not_found

module type S = sig
  val wallet_summary : Hl_domain.Wallet.t -> (Hl_domain.Wallet_summary.t, error) result
  val account_summary : Hl_domain.Wallet.t -> (Hl_domain.Account_summary.t, error) result
  val pair_quote : Hl_domain.Market.t -> (Hl_domain.Pair_quote.t, error) result
end

let error_to_string = function
  | Query_unavailable -> "The read-only exchange query is unavailable."
  | Invalid_query_response -> "The exchange returned an invalid read response."
  | Market_not_found -> "The requested pair is not listed by the exchange."
;;
