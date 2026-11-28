(** Required read-side operations used by the wallet, account, and pair
    commands. The domain-facing results contain no transport JSON. *)
type error =
  | Query_unavailable
  | Invalid_query_response
  | Market_not_found

module type S = sig
  val wallet_summary : Hl_domain.Wallet.t -> (Hl_domain.Wallet_summary.t, error) result
  val account_summary : Hl_domain.Wallet.t -> (Hl_domain.Account_summary.t, error) result
  val pair_quote : Hl_domain.Market.t -> (Hl_domain.Pair_quote.t, error) result
end

val error_to_string : error -> string
