module type Config = sig
  val network : Network.t
end

module Make (Http : Http.S) (Config : Config) = struct
  let ( let* ) result continue = Result.bind result continue

  let member name = function
    | `Assoc fields -> List.assoc_opt name fields
    | _ -> None
  ;;

  let request name input =
    match Info_query.of_sdk_call ~name ~request:input with
    | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response
    | Ok query ->
      (match
         Http.post
           ~uri:(Network.api_url Config.network)
           ~path:(Info_query.path query)
           ~body:(Info_query.to_json query)
       with
       | Ok response -> Ok response
       | Error _ -> Error Hl_ports.Read_queries.Query_unavailable)
  ;;

  let required name value =
    match member name value with
    | Some value -> Ok value
    | None -> Error Hl_ports.Read_queries.Invalid_query_response
  ;;

  let string name value =
    let* value = required name value in
    match value with
    | `String text -> Ok text
    | _ -> Error Hl_ports.Read_queries.Invalid_query_response
  ;;

  let decimal name value =
    let* text = string name value in
    match Hl_domain.Decimal.of_string text with
    | Ok number -> Ok number
    | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response
  ;;

  let market name =
    match Hl_domain.Market.of_string name with
    | Ok market -> Ok market
    | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response
  ;;

  let parse_wallet_balance json =
    let* token = string "coin" json in
    let* total = decimal "total" json in
    let* hold = decimal "hold" json in
    match Hl_domain.Wallet_summary.balance ~token ~total ~hold with
    | Ok balance -> Ok balance
    | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response
  ;;

  let wallet_summary wallet =
    let request_json = `Assoc [ "user", `String (Hl_domain.Wallet.to_string wallet) ] in
    let* response = request "info_spot_user_state" request_json in
    let* balances =
      match member "balances" response with
      | Some (`List balances) ->
        let rec parse = function
          | [] -> Ok []
          | balance :: rest ->
            let* balance = parse_wallet_balance balance in
            let* rest = parse rest in
            Ok (balance :: rest)
        in
        parse balances
      | _ -> Error Hl_ports.Read_queries.Invalid_query_response
    in
    Ok (Hl_domain.Wallet_summary.create ~wallet ~balances)
  ;;

  let parse_position json =
    let* coin = string "coin" json in
    let* market = market coin in
    let* size = decimal "szi" json in
    let entry_price =
      match member "entryPx" json with
      | None | Some `Null -> Ok None
      | Some (`String text) ->
        (match Hl_domain.Price.of_string text with
         | Ok price -> Ok (Some price)
         | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response)
      | Some _ -> Error Hl_ports.Read_queries.Invalid_query_response
    in
    let* entry_price = entry_price in
    Ok (Hl_domain.Account_summary.position ~market ~size ~entry_price)
  ;;

  let account_summary wallet =
    let request_json =
      `Assoc [ "user", `String (Hl_domain.Wallet.to_string wallet); "dex", `String "" ]
    in
    let* response = request "info_user_state" request_json in
    let* asset_positions =
      match member "assetPositions" response with
      | Some (`List positions) -> Ok positions
      | _ -> Error Hl_ports.Read_queries.Invalid_query_response
    in
    let rec parse_positions = function
      | [] -> Ok []
      | position_json :: rest ->
        let* position_json = required "position" position_json in
        let* position = parse_position position_json in
        let* rest = parse_positions rest in
        (match Hl_domain.Decimal.sign (Hl_domain.Account_summary.size position) with
         | Hl_domain.Decimal.Zero -> Ok rest
         | Hl_domain.Decimal.Negative | Hl_domain.Decimal.Positive -> Ok (position :: rest))
    in
    let* positions = parse_positions asset_positions in
    Ok (Hl_domain.Account_summary.create ~wallet ~positions)
  ;;

  let find_pair market response =
    let* universe =
      match member "universe" response with
      | Some (`List values) -> Ok values
      | _ -> Error Hl_ports.Read_queries.Invalid_query_response
    in
    let name = Hl_domain.Market.to_string market in
    let rec find = function
      | [] -> Error Hl_ports.Read_queries.Market_not_found
      | item :: rest ->
        (match member "name" item, member "szDecimals" item with
         | Some (`String candidate), Some (`Int size_decimals)
           when String.equal candidate name -> Ok size_decimals
         | Some (`String _), Some (`Int _) -> find rest
         | _ -> Error Hl_ports.Read_queries.Invalid_query_response)
    in
    find universe
  ;;

  let pair_quote market =
    let metadata_request = `Assoc [ "dex", `String "" ] in
    let* metadata = request "info_meta" metadata_request in
    let* size_decimals = find_pair market metadata in
    let mids_request = `Assoc [ "dex", `String "" ] in
    let* mids = request "info_all_mids" mids_request in
    let name = Hl_domain.Market.to_string market in
    let* mid_text =
      match member name mids with
      | Some (`String price) -> Ok price
      | _ -> Error Hl_ports.Read_queries.Market_not_found
    in
    let* mid =
      match Hl_domain.Price.of_string mid_text with
      | Ok price -> Ok price
      | Error _ -> Error Hl_ports.Read_queries.Invalid_query_response
    in
    match Hl_domain.Pair_quote.create ~market ~mid ~size_decimals with
    | Ok quote -> Ok quote
    | Error Hl_domain.Pair_quote.Invalid_size_precision ->
      Error Hl_ports.Read_queries.Invalid_query_response
  ;;
end
