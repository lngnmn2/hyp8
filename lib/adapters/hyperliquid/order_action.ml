module Common = Exchange_action_common

let ( let* ) result continue = Result.bind result continue

let tif_value fields =
  let open Common in
  let* value = required "order_type" fields in
  match value with
  | `Assoc [ ("limit", `Assoc [ ("tif", (`String _ as tif)) ]) ] ->
    Ok (`Assoc [ "limit", `Assoc [ "tif", tif ] ])
  | `Assoc [ ("trigger", trigger) ] -> Ok (`Assoc [ "trigger", trigger ])
  | _ -> invalid "order_type must be a supported Hyperliquid order type"
;;

let order_fields context fields =
  let open Common in
  let* coin = string_field "coin" fields in
  let* asset, _size_decimals = market_details context coin in
  let* is_buy = bool_field "is_buy" fields in
  let* limit_px = decimal_field "limit_px" fields in
  let* limit_px = sdk_float_to_wire limit_px in
  let* size = decimal_field "sz" fields in
  let* size = sdk_float_to_wire size in
  let* reduce_only = bool_field "reduce_only" fields in
  let* order_type = tif_value fields in
  let* client_id =
    match field "cloid" fields with
    | Some (`String value) -> Ok [ "c", `String value ]
    | Some _ -> invalid "cloid must be a string"
    | None -> Ok []
  in
  Ok
    (`Assoc
        ([ "a", `Int asset
         ; "b", `Bool is_buy
         ; "p", `String limit_px
         ; "s", `String size
         ; "r", `Bool reduce_only
         ; "t", order_type
         ]
         @ client_id))
;;

let order_action context requests =
  let open Common in
  let rec collect = function
    | [] -> Ok []
    | request :: rest ->
      let* fields = object_fields request in
      let* order = order_fields context fields in
      let* orders = collect rest in
      Ok (order :: orders)
  in
  let* orders = collect requests in
  Ok
    (`Assoc [ "type", `String "order"; "orders", `List orders; "grouping", `String "na" ])
;;

let market_order context ~market ~is_buy ~size ~mid ~slippage ~reduce_only =
  let open Common in
  let* asset, size_decimals = market_details context market in
  let* middle =
    match Hl_domain.Decimal.of_string mid with
    | Ok value -> Ok value
    | Error _ -> invalid "mid must be a finite decimal"
  in
  let* slip =
    match Hl_domain.Decimal.of_string slippage with
    | Ok value -> Ok value
    | Error _ -> invalid "slippage must be a finite decimal"
  in
  let* size_value =
    match Hl_domain.Decimal.of_string size with
    | Ok value -> Ok value
    | Error _ -> invalid "size must be a finite decimal"
  in
  let one =
    match Hl_domain.Decimal.of_string "1" with
    | Ok value -> Ok value
    | Error _ -> invalid "could not construct a decimal constant"
  in
  let* one = one in
  let adjustment =
    let one = one in
    match is_buy with
    | true -> Ok (Hl_domain.Decimal.add one slip)
    | false ->
      (match Hl_domain.Decimal.of_string ("-" ^ Hl_domain.Decimal.to_string slip) with
       | Ok negative_slip -> Ok (Hl_domain.Decimal.add one negative_slip)
       | Error _ -> invalid "slippage must be a finite decimal")
  in
  let* adjustment = adjustment in
  let* significant_price =
    match
      Hl_domain.Decimal.round_significant
        ~digits:5
        (Hl_domain.Decimal.multiply middle adjustment)
    with
    | Ok price -> Ok price
    | Error Hl_domain.Decimal.Invalid_precision -> invalid "invalid price precision"
  in
  let* price =
    match
      Hl_domain.Decimal.round_places ~places:(max 0 (6 - size_decimals)) significant_price
    with
    | Ok price -> Ok price
    | Error Hl_domain.Decimal.Invalid_precision -> invalid "invalid price precision"
  in
  let* size_value =
    match Hl_domain.Decimal.round_places ~places:8 size_value with
    | Ok size -> Ok size
    | Error Hl_domain.Decimal.Invalid_precision -> invalid "invalid size precision"
  in
  let* price = sdk_float_to_wire (Hl_domain.Decimal.to_string price) in
  let* size = sdk_float_to_wire (Hl_domain.Decimal.to_string size_value) in
  Ok
    (`Assoc
        [ "type", `String "order"
        ; ( "orders"
          , `List
              [ `Assoc
                  [ "a", `Int asset
                  ; "b", `Bool is_buy
                  ; "p", `String price
                  ; "s", `String size
                  ; "r", `Bool reduce_only
                  ; "t", `Assoc [ "limit", `Assoc [ "tif", `String "Ioc" ] ]
                  ]
              ] )
        ; "grouping", `String "na"
        ])
;;

let of_call ~context ~name ~request =
  let open Common in
  let* fields = object_fields request in
  match name with
  | "order" | "bulk_orders" ->
    let* orders =
      match name with
      | "order" -> Ok [ request ]
      | _ -> array_field "orders" fields
    in
    order_action context orders
  | "modify_order" | "bulk_modify_orders_new" ->
    let* modifies =
      match name with
      | "modify_order" -> Ok [ request ]
      | _ -> array_field "modifies" fields
    in
    let rec encode_modifies = function
      | [] -> Ok []
      | modify :: rest ->
        let* modify_fields = object_fields modify in
        let* oid = int_field "oid" modify_fields in
        let* order = required "order" modify_fields in
        let* order_input_fields = object_fields order in
        let* wire_order = order_fields context order_input_fields in
        let* tail = encode_modifies rest in
        Ok (`Assoc [ "oid", `Int oid; "order", wire_order ] :: tail)
    in
    let* modifies = encode_modifies modifies in
    Ok (`Assoc [ "type", `String "batchModify"; "modifies", `List modifies ])
  | "market_open" ->
    let* market = string_field "market" fields in
    let* side = string_field "side" fields in
    let* size = decimal_field "size" fields in
    let* mid = string_field "mid" fields in
    let* slippage = decimal_field "slippage" fields in
    let* is_buy =
      match side with
      | "buy" -> Ok true
      | "sell" -> Ok false
      | _ -> invalid "side must be buy or sell"
    in
    market_order context ~market ~is_buy ~size ~mid ~slippage ~reduce_only:false
  | "market_close" ->
    let* market = string_field "market" fields in
    let* position_size = decimal_field "position_size" fields in
    let* mid = string_field "mid" fields in
    let* slippage = decimal_field "slippage" fields in
    let* position =
      match Hl_domain.Decimal.of_string position_size with
      | Ok value -> Ok value
      | Error _ -> invalid "position_size must be a finite decimal"
    in
    let is_buy = Hl_domain.Decimal.sign position = Hl_domain.Decimal.Negative in
    let size =
      match Hl_domain.Decimal.sign position with
      | Hl_domain.Decimal.Negative ->
        String.sub
          (Hl_domain.Decimal.to_string position)
          1
          (String.length (Hl_domain.Decimal.to_string position) - 1)
      | Hl_domain.Decimal.Zero | Hl_domain.Decimal.Positive ->
        Hl_domain.Decimal.to_string position
    in
    market_order context ~market ~is_buy ~size ~mid ~slippage ~reduce_only:true
  | _ -> Error (Unknown_operation name)
;;
