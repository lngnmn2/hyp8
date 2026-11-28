module Common = Exchange_action_common

let ( let* ) result continue = Result.bind result continue

let of_call ~context ~name ~request =
  let open Common in
  let* fields = object_fields request in
  match name with
  | "update_leverage" ->
    let* market = string_field "market" fields in
    let* asset = market_asset context market in
    let* leverage = int_field "leverage" fields in
    let* is_cross = bool_field "is_cross" fields in
    Ok
      (`Assoc
          [ "type", `String "updateLeverage"
          ; "asset", `Int asset
          ; "isCross", `Bool is_cross
          ; "leverage", `Int leverage
          ])
  | "update_isolated_margin" ->
    let* market = string_field "market" fields in
    let* asset = market_asset context market in
    let* amount = decimal_field "amount_usd" fields in
    let* amount =
      match Hl_domain.Decimal.of_string amount with
      | Ok value -> Ok value
      | Error _ -> invalid "amount_usd must be a finite decimal"
    in
    let* ntli = sdk_usd_to_int amount in
    Ok
      (`Assoc
          [ "type", `String "updateIsolatedMargin"
          ; "asset", `Int asset
          ; "isBuy", `Bool true
          ; "ntli", `Int ntli
          ])
  | "set_referrer" ->
    let* code = string_field "code" fields in
    Ok (`Assoc [ "type", `String "setReferrer"; "code", `String code ])
  | "create_sub_account" ->
    let* name = string_field "name" fields in
    Ok (`Assoc [ "type", `String "createSubAccount"; "name", `String name ])
  | _ -> Error (Unknown_operation name)
;;
