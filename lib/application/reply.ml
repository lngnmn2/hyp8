type t =
  | Preflight_step of string
  | Preflight_failed of string
  | Help
  | Invalid_command of Command.error
  | Previewed_order of Hl_domain.Order.t
  | Submitted_order of Hl_domain.Order.t
  | Submission_failed of Hl_ports.Order_submission.error
  | Wallet_shown of Hl_domain.Wallet_summary.t
  | Account_shown of Hl_domain.Account_summary.t
  | Pair_shown of Hl_domain.Pair_quote.t
  | Query_failed of Hl_ports.Read_queries.error
  | Goodbye

let submission_error_equal left right =
  match left, right with
  | ( Hl_ports.Order_submission.Clock_unavailable
    , Hl_ports.Order_submission.Clock_unavailable )
  | ( Hl_ports.Order_submission.Signer_unavailable
    , Hl_ports.Order_submission.Signer_unavailable )
  | ( Hl_ports.Order_submission.Transport_unavailable
    , Hl_ports.Order_submission.Transport_unavailable )
  | ( Hl_ports.Order_submission.Market_data_unavailable
    , Hl_ports.Order_submission.Market_data_unavailable )
  | Hl_ports.Order_submission.Unknown_market, Hl_ports.Order_submission.Unknown_market
  | ( Hl_ports.Order_submission.Exchange_rejected
    , Hl_ports.Order_submission.Exchange_rejected )
  | ( Hl_ports.Order_submission.Invalid_exchange_response
    , Hl_ports.Order_submission.Invalid_exchange_response ) -> true
  | _ -> false
;;

let equal left right =
  match left, right with
  | Help, Help | Goodbye, Goodbye -> true
  | Preflight_step left, Preflight_step right
  | Preflight_failed left, Preflight_failed right -> String.equal left right
  | Invalid_command left, Invalid_command right -> Command.error_equal left right
  | Previewed_order left, Previewed_order right
  | Submitted_order left, Submitted_order right -> Hl_domain.Order.equal left right
  | Submission_failed left, Submission_failed right -> submission_error_equal left right
  | Wallet_shown left, Wallet_shown right -> Hl_domain.Wallet_summary.equal left right
  | Account_shown left, Account_shown right -> Hl_domain.Account_summary.equal left right
  | Pair_shown left, Pair_shown right -> Hl_domain.Pair_quote.equal left right
  | ( Query_failed Hl_ports.Read_queries.Query_unavailable
    , Query_failed Hl_ports.Read_queries.Query_unavailable )
  | ( Query_failed Hl_ports.Read_queries.Invalid_query_response
    , Query_failed Hl_ports.Read_queries.Invalid_query_response )
  | ( Query_failed Hl_ports.Read_queries.Market_not_found
    , Query_failed Hl_ports.Read_queries.Market_not_found ) -> true
  | _ -> false
;;
