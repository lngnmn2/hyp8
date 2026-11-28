module Common = Exchange_action_common

let ( let* ) result continue = Result.bind result continue

let of_call ~context ~name ~request =
  let open Common in
  let* fields = object_fields request in
  match name with
  | "usd_class_transfer" ->
    let* amount = decimal_field "amount" fields in
    let* to_perp = bool_field "to_perp" fields in
    let amount =
      match context.vault_address with
      | None -> amount
      | Some vault -> amount ^ " subaccount:" ^ vault
    in
    Ok
      (user_action
         context
         [ "type", `String "usdClassTransfer"
         ; "amount", `String amount
         ; "toPerp", `Bool to_perp
         ])
  | "send_asset" ->
    let* destination = string_field "destination" fields in
    let* source_dex = string_field "source_dex" fields in
    let* destination_dex = string_field "destination_dex" fields in
    let* token = string_field "token" fields in
    let* amount = decimal_field "amount" fields in
    Ok
      (user_action
         context
         [ "type", `String "sendAsset"
         ; "destination", `String destination
         ; "sourceDex", `String source_dex
         ; "destinationDex", `String destination_dex
         ; "token", `String token
         ; "amount", `String amount
         ; "fromSubAccount", `String (Option.value context.vault_address ~default:"")
         ])
  | "sub_account_transfer" ->
    let* user = string_field "sub_account_user" fields in
    let* is_deposit = bool_field "is_deposit" fields in
    let* usd = int_field "usd" fields in
    Ok
      (`Assoc
          [ "type", `String "subAccountTransfer"
          ; "subAccountUser", `String user
          ; "isDeposit", `Bool is_deposit
          ; "usd", `Int usd
          ])
  | "sub_account_spot_transfer" ->
    let* user = string_field "sub_account_user" fields in
    let* is_deposit = bool_field "is_deposit" fields in
    let* token = string_field "token" fields in
    let* amount = decimal_field "amount" fields in
    Ok
      (`Assoc
          [ "type", `String "subAccountSpotTransfer"
          ; "subAccountUser", `String user
          ; "isDeposit", `Bool is_deposit
          ; "token", `String token
          ; "amount", `String amount
          ])
  | "vault_usd_transfer" ->
    let* vault = string_field "vault_address" fields in
    let* is_deposit = bool_field "is_deposit" fields in
    let* usd = int_field "usd" fields in
    Ok
      (`Assoc
          [ "type", `String "vaultTransfer"
          ; "vaultAddress", `String vault
          ; "isDeposit", `Bool is_deposit
          ; "usd", `Int usd
          ])
  | "usd_transfer" ->
    let* amount = decimal_field "amount" fields in
    let* destination = string_field "destination" fields in
    Ok
      (timed_user_action
         context
         [ "type", `String "usdSend"
         ; "amount", `String amount
         ; "destination", `String destination
         ; "time", context_nonce context
         ])
  | "spot_transfer" ->
    let* amount = decimal_field "amount" fields in
    let* destination = string_field "destination" fields in
    let* token = string_field "token" fields in
    Ok
      (timed_user_action
         context
         [ "type", `String "spotSend"
         ; "amount", `String amount
         ; "destination", `String destination
         ; "token", `String token
         ; "time", context_nonce context
         ])
  | "withdraw_from_bridge" ->
    let* amount = decimal_field "amount" fields in
    let* destination = string_field "destination" fields in
    Ok
      (timed_user_action
         context
         [ "type", `String "withdraw3"
         ; "amount", `String amount
         ; "destination", `String destination
         ; "time", context_nonce context
         ])
  | _ -> Error (Unknown_operation name)
;;
