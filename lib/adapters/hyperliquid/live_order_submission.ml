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
    (Mid_prices : Mid_prices) =
struct
  module Client = Live_exchange.Make (Http) (Signer) (Clock)

  type build_error =
    | Market_data_unavailable
    | Unknown_market
    | Invalid_action

  let ( let* ) result continue = Result.bind result continue

  let convert_action_error = function
    | Exchange_action.Unknown_market _ -> Unknown_market
    | Exchange_action.Unknown_operation _ | Exchange_action.Invalid_request _ ->
      Invalid_action
  ;;

  let time_in_force_json = function
    | Hl_domain.Time_in_force.Gtc -> "Gtc"
    | Hl_domain.Time_in_force.Ioc -> "Ioc"
    | Hl_domain.Time_in_force.Alo -> "Alo"
  ;;

  let market_order_request order market price =
    `Assoc
      [ "coin", `String market
      ; "is_buy", `Bool (Hl_domain.Order.side order = Hl_domain.Side.Buy)
      ; "sz", `String (Hl_domain.Quantity.to_string (Hl_domain.Order.quantity order))
      ; "limit_px", `String price
      ; "order_type", `Assoc [ "limit", `Assoc [ "tif", `String "Ioc" ] ]
      ; ( "reduce_only"
        , `Bool
            (Hl_domain.Order.position_effect order = Hl_domain.Position_effect.Reduce_only)
        )
      ]
  ;;

  let action_for_order order =
    let market = Hl_domain.Market.to_string (Hl_domain.Order.market order) in
    let context =
      { Exchange_action.network = Config.network
      ; wallet_address = Config.wallet_address
      ; vault_address = Config.vault_address
      ; nonce = 0L
      ; market_catalog = Config.market_catalog
      }
    in
    match Hl_domain.Order.kind order with
    | Hl_domain.Order_kind.Limit { price; time_in_force } ->
      let request =
        `Assoc
          [ "coin", `String market
          ; "is_buy", `Bool (Hl_domain.Order.side order = Hl_domain.Side.Buy)
          ; "sz", `String (Hl_domain.Quantity.to_string (Hl_domain.Order.quantity order))
          ; "limit_px", `String (Hl_domain.Price.to_string price)
          ; ( "order_type"
            , `Assoc
                [ "limit", `Assoc [ "tif", `String (time_in_force_json time_in_force) ] ]
            )
          ; ( "reduce_only"
            , `Bool
                (Hl_domain.Order.position_effect order
                 = Hl_domain.Position_effect.Reduce_only) )
          ]
      in
      Exchange_action.of_sdk_call ~context ~name:"order" ~request
      |> Result.map_error convert_action_error
    | Hl_domain.Order_kind.Market ->
      (match Mid_prices.mid_price (Hl_domain.Order.market order) with
       | Error _ -> Error Market_data_unavailable
       | Ok mid ->
         (match Hl_domain.Order.position_effect order with
          | Hl_domain.Position_effect.May_open_or_close ->
            Exchange_action.of_sdk_call
              ~context
              ~name:"market_open"
              ~request:
                (`Assoc
                    [ "market", `String market
                    ; ( "side"
                      , `String (Hl_domain.Side.to_string (Hl_domain.Order.side order)) )
                    ; ( "size"
                      , `String
                          (Hl_domain.Quantity.to_string (Hl_domain.Order.quantity order))
                      )
                    ; "mid", `String (Hl_domain.Price.to_string mid)
                    ; "slippage", `String "0.05"
                    ])
            |> Result.map_error convert_action_error
          | Hl_domain.Position_effect.Reduce_only ->
            let* _asset_index, size_decimals =
              match Config.market_catalog market with
              | Some metadata -> Ok metadata
              | None -> Error Unknown_market
            in
            let decimal text =
              match Hl_domain.Decimal.of_string text with
              | Ok value -> Ok value
              | Error _ -> Error Invalid_action
            in
            let* mid_decimal = decimal (Hl_domain.Price.to_string mid) in
            let* slippage = decimal "0.05" in
            let* one = decimal "1" in
            let* negative_slippage =
              decimal ("-" ^ Hl_domain.Decimal.to_string slippage)
            in
            let adjustment =
              match Hl_domain.Order.side order with
              | Hl_domain.Side.Buy -> Hl_domain.Decimal.add one slippage
              | Hl_domain.Side.Sell -> Hl_domain.Decimal.add one negative_slippage
            in
            let* significant_price =
              match
                Hl_domain.Decimal.round_significant
                  ~digits:5
                  (Hl_domain.Decimal.multiply mid_decimal adjustment)
              with
              | Ok price -> Ok price
              | Error Hl_domain.Decimal.Invalid_precision -> Error Invalid_action
            in
            let* sdk_price =
              match
                Hl_domain.Decimal.round_places
                  ~places:(max 0 (6 - size_decimals))
                  significant_price
              with
              | Ok price -> Ok price
              | Error Hl_domain.Decimal.Invalid_precision -> Error Invalid_action
            in
            let price = Hl_domain.Decimal.to_string sdk_price in
            Exchange_action.of_sdk_call
              ~context
              ~name:"order"
              ~request:(market_order_request order market price)
            |> Result.map_error convert_action_error))
  ;;

  let response_outcome = function
    | `Assoc fields ->
      (match List.assoc_opt "status" fields with
       | Some (`String "ok") -> Ok Hl_ports.Order_submission.Submitted
       | Some (`String "err") -> Error Hl_ports.Order_submission.Exchange_rejected
       | _ -> Error Hl_ports.Order_submission.Invalid_exchange_response)
    | _ -> Error Hl_ports.Order_submission.Invalid_exchange_response
  ;;

  let submit order =
    match action_for_order order with
    | Error Unknown_market -> Error Hl_ports.Order_submission.Unknown_market
    | Error Market_data_unavailable ->
      Error Hl_ports.Order_submission.Market_data_unavailable
    | Error Invalid_action -> Error Hl_ports.Order_submission.Invalid_exchange_response
    | Ok action ->
      (match
         Client.execute ~network:Config.network ?vault_address:Config.vault_address action
       with
       | Error (Client.Action_failure _) ->
         Error Hl_ports.Order_submission.Invalid_exchange_response
       | Error (Client.Clock_failure _) ->
         Error Hl_ports.Order_submission.Clock_unavailable
       | Error (Client.Signing_failure _) ->
         Error Hl_ports.Order_submission.Signer_unavailable
       | Error (Client.Transport_failure _) ->
         Error Hl_ports.Order_submission.Transport_unavailable
       | Ok response -> response_outcome response)
  ;;
end
