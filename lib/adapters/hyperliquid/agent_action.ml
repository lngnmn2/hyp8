module Common = Exchange_action_common

let ( let* ) result continue = Result.bind result continue

let normalize_multi_sig_inner_action action =
  let open Common in
  let* fields = object_fields action in
  match field "type" fields, field "abstraction" fields with
  | Some (`String "userSetAbstraction"), Some (`String abstraction) ->
    let wire_value =
      match abstraction with
      | "disabled" -> Some "i"
      | "unifiedAccount" -> Some "u"
      | "portfolioMargin" -> Some "p"
      | _ -> None
    in
    (match wire_value with
     | None -> Ok action
     | Some value ->
       Ok
         (`Assoc
             (List.map
                (fun (key, current) ->
                   match key with
                   | "abstraction" -> key, `String value
                   | _ -> key, current)
                fields)))
  | _ -> Ok action
;;

let of_call ~context ~name ~request =
  let open Common in
  let* fields = object_fields request in
  match name with
  | "token_delegate" ->
    let* validator = string_field "validator" fields in
    let* wei = int_field "wei" fields in
    let* is_undelegate = bool_field "is_undelegate" fields in
    Ok
      (user_action
         context
         [ "type", `String "tokenDelegate"
         ; "validator", `String validator
         ; "wei", `Int wei
         ; "isUndelegate", `Bool is_undelegate
         ])
  | "approve_agent" ->
    let* name = string_field "name" fields in
    let* address = string_field "generated_agent_address" fields in
    Ok
      (user_action
         context
         [ "type", `String "approveAgent"
         ; "agentAddress", `String address
         ; "agentName", `String name
         ])
  | "approve_builder_fee" ->
    let* builder = string_field "builder" fields in
    let* max_fee_rate = string_field "max_fee_rate" fields in
    Ok
      (user_action
         context
         [ "type", `String "approveBuilderFee"
         ; "builder", `String builder
         ; "maxFeeRate", `String max_fee_rate
         ])
  | "convert_to_multi_sig_user" ->
    let* users = array_field "authorized_users" fields in
    let* users =
      let rec convert = function
        | [] -> Ok []
        | user :: tail ->
          let* user = string_value user in
          let* tail = convert tail in
          Ok (user :: tail)
      in
      convert users
    in
    let* threshold = int_field "threshold" fields in
    let user_json =
      String.concat
        ", "
        (List.map (fun user -> Yojson.Safe.to_string (`String user)) users)
    in
    let signers =
      Printf.sprintf "{\"authorizedUsers\": [%s], \"threshold\": %d}" user_json threshold
    in
    Ok
      (user_action
         context
         [ "type", `String "convertToMultiSigUser"; "signers", `String signers ])
  | "multi_sig" ->
    let* user = string_field "multi_sig_user" fields in
    let* inner_action = required "inner_action" fields in
    let* inner_action = normalize_multi_sig_inner_action inner_action in
    let* signatures = array_field "signatures" fields in
    Ok
      (`Assoc
          [ "type", `String "multiSig"
          ; "signatureChainId", `String (Network.signature_chain_id context.network)
          ; "signatures", `List signatures
          ; ( "payload"
            , `Assoc
                [ "multiSigUser", `String (String.lowercase_ascii user)
                ; ( "outerSigner"
                  , `String
                      (String.lowercase_ascii
                         (Hl_domain.Wallet.to_string context.wallet_address)) )
                ; "action", inner_action
                ] )
          ])
  | "agent_enable_dex_abstraction" ->
    Ok (`Assoc [ "type", `String "agentEnableDexAbstraction" ])
  | "agent_set_abstraction" ->
    let* abstraction = string_field "abstraction" fields in
    Ok
      (`Assoc
          [ "type", `String "agentSetAbstraction"; "abstraction", `String abstraction ])
  | "user_dex_abstraction" ->
    let* user = string_field "user" fields in
    let* enabled = bool_field "enabled" fields in
    Ok
      (user_action
         context
         [ "type", `String "userDexAbstraction"
         ; "user", `String user
         ; "enabled", `Bool enabled
         ])
  | "user_set_abstraction" ->
    let* user = string_field "user" fields in
    let* abstraction = string_field "abstraction" fields in
    Ok
      (user_action
         context
         [ "type", `String "userSetAbstraction"
         ; "user", `String user
         ; "abstraction", `String abstraction
         ])
  | "noop" -> Ok (`Assoc [ "type", `String "noop" ])
  | _ -> Error (Unknown_operation name)
;;
