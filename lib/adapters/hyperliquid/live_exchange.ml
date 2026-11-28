module Make (Http : Http.S) (Signer : Signer.S) (Clock : Clock.S) = struct
  type error =
    | Action_failure of Exchange_action.error
    | Clock_failure of string
    | Signing_failure of string
    | Transport_failure of string

  let error_to_string = function
    | Action_failure (Exchange_action.Unknown_operation name) ->
      "action: unsupported operation " ^ name
    | Action_failure (Exchange_action.Invalid_request message) -> "action: " ^ message
    | Action_failure (Exchange_action.Unknown_market market) ->
      "action: unknown market " ^ market
    | Clock_failure message -> "clock: " ^ message
    | Signing_failure message -> "signer: " ^ message
    | Transport_failure message -> "HTTP: " ^ message
  ;;

  let execute_at
        ~network
        ~nonce
        ?vault_address
        ?expires_after
        ~signing_vault_address
        action
    =
    let action_json = Exchange_action.to_json action in
    match
      Signer.sign
        ~network
        ~nonce
        ~vault_address:signing_vault_address
        ~expires_after
        ~action:action_json
    with
    | Error error -> Error (Signing_failure (Signer.error_to_string error))
    | Ok signature ->
      let request =
        Exchange_request.create
          ~action:action_json
          ~nonce
          ~signature
          ~vault_address
          ~expires_after
      in
      (match
         Http.post
           ~uri:(Network.api_url network)
           ~path:(Exchange_request.path request)
           ~body:(Exchange_request.payload request)
       with
       | Ok response -> Ok response
       | Error error -> Error (Transport_failure (Http.error_to_string error)))
  ;;

  let execute ~network ?vault_address ?expires_after action =
    match Clock.now_ms () with
    | Error error -> Error (Clock_failure (Clock.error_to_string error))
    | Ok nonce ->
      execute_at
        ~network
        ~nonce
        ?vault_address
        ?expires_after
        ~signing_vault_address:vault_address
        action
  ;;

  let signing_vault_for_sdk_call ~name ~request ~vault_address =
    match name with
    | "set_referrer"
    | "create_sub_account"
    | "sub_account_transfer"
    | "sub_account_spot_transfer"
    | "vault_usd_transfer"
    | "usd_class_transfer"
    | "send_asset" -> None
    | "multi_sig" ->
      (match request with
       | `Assoc fields ->
         (match List.assoc_opt "vault_address" fields with
          | Some (`String value) -> Some value
          | _ -> None)
       | _ -> None)
    | _ -> vault_address
  ;;

  let execute_sdk_call
        ~network
        ~wallet_address
        ?vault_address
        ?expires_after
        ~market_catalog
        ~name
        ~request
        ()
    =
    match Clock.now_ms () with
    | Error error -> Error (Clock_failure (Clock.error_to_string error))
    | Ok nonce ->
      let context =
        { Exchange_action.network; wallet_address; vault_address; nonce; market_catalog }
      in
      (match Exchange_action.of_sdk_call ~context ~name ~request with
       | Error error -> Error (Action_failure error)
       | Ok action ->
         execute_at
           ~network
           ~nonce
           ?vault_address
           ?expires_after
           ~signing_vault_address:
             (signing_vault_for_sdk_call ~name ~request ~vault_address)
           action)
  ;;

  let query ~network info_query =
    match
      Http.post
        ~uri:(Network.api_url network)
        ~path:(Info_query.path info_query)
        ~body:(Info_query.to_json info_query)
    with
    | Ok response -> Ok response
    | Error error -> Error (Transport_failure (Http.error_to_string error))
  ;;
end
