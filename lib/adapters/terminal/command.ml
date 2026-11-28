let is_whitespace = function
  | ' ' | '\t' | '\n' | '\r' | '\011' | '\012' -> true
  | _ -> false
;;

let split_words text =
  let rec split current words = function
    | [] ->
      (match current with
       | [] -> List.rev words
       | _ ->
         let word = String.of_seq (List.to_seq (List.rev current)) in
         List.rev (word :: words))
    | character :: characters ->
      (match is_whitespace character with
       | true ->
         (match current with
          | [] -> split [] words characters
          | _ ->
            let word = String.of_seq (List.to_seq (List.rev current)) in
            split [] (word :: words) characters)
       | false -> split (character :: current) words characters)
  in
  split [] [] (List.of_seq (String.to_seq text))
;;

let parse_position_effect = function
  | [] -> Ok Hl_domain.Position_effect.May_open_or_close
  | [ "reduce-only" ] -> Ok Hl_domain.Position_effect.Reduce_only
  | _ -> Error Hl_application.Command.Invalid_syntax
;;

let parse_limit_kind price_text time_in_force_text =
  let open Core.Result.Let_syntax in
  let%bind price =
    Hl_domain.Price.of_string price_text
    |> Stdlib.Result.map_error (fun error -> Hl_application.Command.Invalid_price error)
  in
  let%map time_in_force =
    Hl_domain.Time_in_force.of_string time_in_force_text
    |> Stdlib.Result.map_error (fun error ->
      Hl_application.Command.Invalid_time_in_force error)
  in
  Hl_domain.Order_kind.Limit { price; time_in_force }
;;

let parse_order side_text market_text quantity_text kind position_effect =
  let open Core.Result.Let_syntax in
  let%bind side =
    Hl_domain.Side.of_string side_text
    |> Stdlib.Result.map_error (fun error -> Hl_application.Command.Invalid_side error)
  in
  let%bind market =
    Hl_domain.Market.of_string market_text
    |> Stdlib.Result.map_error (fun error -> Hl_application.Command.Invalid_market error)
  in
  let%bind quantity =
    Hl_domain.Quantity.of_string quantity_text
    |> Stdlib.Result.map_error (fun error ->
      Hl_application.Command.Invalid_quantity error)
  in
  let%bind kind = kind in
  let%map position_effect = position_effect in
  Hl_application.Command.Place_order
    (Hl_domain.Order.create ~market ~side ~quantity ~kind ~position_effect)
;;

let parse_wallet_command constructor address_text =
  match Hl_domain.Wallet.of_string address_text with
  | Ok wallet -> Ok (constructor wallet)
  | Error error -> Error (Hl_application.Command.Invalid_wallet error)
;;

let parse_pair market_text =
  match Hl_domain.Market.of_string market_text with
  | Ok market -> Ok (Hl_application.Command.Show_pair market)
  | Error error -> Error (Hl_application.Command.Invalid_market error)
;;

let parse line =
  match split_words line with
  | [] -> Error Hl_application.Command.Empty_input
  | [ "help" ] -> Ok Hl_application.Command.Help
  | [ "quit" ] -> Ok Hl_application.Command.Quit
  | [ "wallet"; address ] ->
    parse_wallet_command (fun wallet -> Hl_application.Command.Show_wallet wallet) address
  | [ "account"; address ] ->
    parse_wallet_command
      (fun wallet -> Hl_application.Command.Show_account wallet)
      address
  | [ "pair"; market ] -> parse_pair market
  | [ "order"; side; market; quantity; "market" ] ->
    parse_order
      side
      market
      quantity
      (Ok Hl_domain.Order_kind.Market)
      (parse_position_effect [])
  | [ "order"; side; market; quantity; "market"; "reduce-only" ] ->
    parse_order
      side
      market
      quantity
      (Ok Hl_domain.Order_kind.Market)
      (parse_position_effect [ "reduce-only" ])
  | [ "order"; side; market; quantity; "limit"; price; time_in_force ] ->
    parse_order
      side
      market
      quantity
      (parse_limit_kind price time_in_force)
      (parse_position_effect [])
  | [ "order"; side; market; quantity; "limit"; price; time_in_force; "reduce-only" ] ->
    parse_order
      side
      market
      quantity
      (parse_limit_kind price time_in_force)
      (parse_position_effect [ "reduce-only" ])
  | ("order" | "wallet" | "account" | "pair") :: _ ->
    Error Hl_application.Command.Invalid_syntax
  | command :: _ -> Error (Hl_application.Command.Unknown_command command)
;;
