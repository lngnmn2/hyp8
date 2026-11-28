(** A response description produced by the REPL application. *)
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

(** Reply equality, including any order or failure carried by the reply. *)
val equal : t -> t -> bool
