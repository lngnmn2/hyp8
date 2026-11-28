type input = (Command.t, Command.error) result

module type Interaction = sig
  val read : unit -> input option
  val write : Reply.t -> unit
end

module type Startup_check = sig
  val run : report:(string -> unit) -> (unit, string) result
end

module Make
    (Interaction : Interaction)
    (Order_submission : Hl_ports.Order_submission.S)
    (Read_queries : Hl_ports.Read_queries.S)
    (Startup_check : Startup_check) =
struct
  let rec next () =
    match Interaction.read () with
    | None -> ()
    | Some input -> handle input

  and handle = function
    | Error error ->
      Interaction.write (Reply.Invalid_command error);
      next ()
    | Ok Command.Help ->
      Interaction.write Reply.Help;
      next ()
    | Ok Command.Quit -> Interaction.write Reply.Goodbye
    | Ok (Command.Place_order order) ->
      (match Order_submission.submit order with
       | Ok Hl_ports.Order_submission.Previewed ->
         Interaction.write (Reply.Previewed_order order);
         next ()
       | Ok Hl_ports.Order_submission.Submitted ->
         Interaction.write (Reply.Submitted_order order);
         next ()
       | Error error ->
         Interaction.write (Reply.Submission_failed error);
         next ())
    | Ok (Command.Show_wallet wallet) ->
      (match Read_queries.wallet_summary wallet with
       | Ok summary -> Interaction.write (Reply.Wallet_shown summary)
       | Error error -> Interaction.write (Reply.Query_failed error));
      next ()
    | Ok (Command.Show_account wallet) ->
      (match Read_queries.account_summary wallet with
       | Ok summary -> Interaction.write (Reply.Account_shown summary)
       | Error error -> Interaction.write (Reply.Query_failed error));
      next ()
    | Ok (Command.Show_pair market) ->
      (match Read_queries.pair_quote market with
       | Ok quote -> Interaction.write (Reply.Pair_shown quote)
       | Error error -> Interaction.write (Reply.Query_failed error));
      next ()
  ;;

  let run () =
    let report message = Interaction.write (Reply.Preflight_step message) in
    match Startup_check.run ~report with
    | Error message -> Interaction.write (Reply.Preflight_failed message)
    | Ok () -> next ()
  ;;
end
