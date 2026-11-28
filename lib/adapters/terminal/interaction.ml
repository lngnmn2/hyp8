let read () =
  Core.Out_channel.output_string Core.Out_channel.stdout "hl> ";
  Core.Out_channel.flush Core.Out_channel.stdout;
  match Core.In_channel.input_line Core.In_channel.stdin with
  | None -> None
  | Some line -> Some (Command.parse line)
;;

let render = function
  | Hl_application.Reply.Preflight_step message -> "[preflight] " ^ message
  | Hl_application.Reply.Preflight_failed message -> "[preflight failed] " ^ message
  | Hl_application.Reply.Help ->
    "Commands:\n"
    ^ "  help\n"
    ^ "  quit\n"
    ^ "  wallet <0x-address>\n"
    ^ "  account <0x-address>\n"
    ^ "  pair <market>\n"
    ^ "  order <buy|sell> <market> <quantity> market [reduce-only]\n"
    ^ "  order <buy|sell> <market> <quantity> limit <price> <gtc|ioc|alo> "
    ^ "[reduce-only]\n"
    ^ "This executable uses paper preview mode; orders are not sent to Hyperliquid."
  | Hl_application.Reply.Invalid_command error ->
    Hl_application.Command.error_to_string error
  | Hl_application.Reply.Previewed_order order ->
    "Paper preview only; no order was sent: "
    ^ Format.asprintf "%a" Hl_domain.Order.pp order
  | Hl_application.Reply.Submitted_order order ->
    "Exchange accepted the order submission; this does not mean it filled: "
    ^ Format.asprintf "%a" Hl_domain.Order.pp order
  | Hl_application.Reply.Submission_failed error ->
    Hl_ports.Order_submission.error_to_string error
  | Hl_application.Reply.Wallet_shown summary ->
    let balance_lines =
      Hl_domain.Wallet_summary.balances summary
      |> List.map (fun balance ->
        "  "
        ^ Hl_domain.Wallet_summary.token balance
        ^ ": total "
        ^ Hl_domain.Decimal.to_string (Hl_domain.Wallet_summary.total balance)
        ^ ", held "
        ^ Hl_domain.Decimal.to_string (Hl_domain.Wallet_summary.hold balance))
    in
    "Wallet "
    ^ Hl_domain.Wallet.to_string (Hl_domain.Wallet_summary.wallet summary)
    ^
      (match balance_lines with
      | [] -> "\n  no spot balances"
      | lines -> "\n" ^ String.concat "\n" lines)
  | Hl_application.Reply.Account_shown summary ->
    let positions =
      Hl_domain.Account_summary.positions summary
      |> List.map (fun position ->
        let entry =
          match Hl_domain.Account_summary.entry_price position with
          | None -> "unknown"
          | Some price -> Hl_domain.Price.to_string price
        in
        "  "
        ^ Hl_domain.Market.to_string (Hl_domain.Account_summary.market position)
        ^ ": size "
        ^ Hl_domain.Decimal.to_string (Hl_domain.Account_summary.size position)
        ^ ", entry "
        ^ entry)
    in
    "Account "
    ^ Hl_domain.Wallet.to_string (Hl_domain.Account_summary.wallet summary)
    ^
      (match positions with
      | [] -> "\n  no open positions"
      | lines -> "\n" ^ String.concat "\n" lines)
  | Hl_application.Reply.Pair_shown quote ->
    "Pair "
    ^ Hl_domain.Market.to_string (Hl_domain.Pair_quote.market quote)
    ^ ": mid "
    ^ Hl_domain.Price.to_string (Hl_domain.Pair_quote.mid quote)
    ^ ", size decimals "
    ^ string_of_int (Hl_domain.Pair_quote.size_decimals quote)
  | Hl_application.Reply.Query_failed error -> Hl_ports.Read_queries.error_to_string error
  | Hl_application.Reply.Goodbye -> "Goodbye."
;;

let write reply =
  Core.Out_channel.output_string Core.Out_channel.stdout (render reply ^ "\n");
  Core.Out_channel.flush Core.Out_channel.stdout
;;
