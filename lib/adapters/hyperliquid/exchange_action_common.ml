type market_catalog = string -> (int * int) option

type context =
  { network : Network.t
  ; wallet_address : Hl_domain.Wallet.t
  ; vault_address : string option
  ; nonce : int64
  ; market_catalog : market_catalog
  }

type error =
  | Unknown_operation of string
  | Invalid_request of string
  | Unknown_market of string

let ( let* ) result continue = Result.bind result continue
let invalid expected = Error (Invalid_request expected)

let object_fields = function
  | `Assoc fields -> Ok fields
  | _ -> invalid "expected an object"
;;

let field name fields = List.assoc_opt name fields

let required name fields =
  match field name fields with
  | Some value -> Ok value
  | None -> invalid ("missing field " ^ name)
;;

let string_value = function
  | `String value -> Ok value
  | _ -> invalid "expected a string"
;;

let bool_value = function
  | `Bool value -> Ok value
  | _ -> invalid "expected a boolean"
;;

let int_value = function
  | `Int value -> Ok value
  | `Intlit value ->
    (match int_of_string_opt value with
     | Some integer -> Ok integer
     | None -> invalid "integer is outside the supported range")
  | _ -> invalid "expected an integer"
;;

let number_as_string = function
  | `String value -> Ok value
  | (`Int _ | `Intlit _ | `Float _) as value -> Ok (Yojson.Safe.to_string value)
  | _ -> invalid "expected a decimal number"
;;

let string_field name fields =
  let* value = required name fields in
  string_value value
;;

let bool_field name fields =
  let* value = required name fields in
  bool_value value
;;

let int_field name fields =
  let* value = required name fields in
  int_value value
;;

let decimal_field name fields =
  let* value = required name fields in
  number_as_string value
;;

let sdk_float_to_wire text =
  let* value =
    match Hl_domain.Decimal.of_string text with
    | Ok value -> Ok value
    | Error _ -> invalid "expected a finite decimal"
  in
  let* rounded =
    match Hl_domain.Decimal.round_places ~places:8 value with
    | Ok rounded -> Ok rounded
    | Error Hl_domain.Decimal.Invalid_precision -> invalid "invalid SDK precision"
  in
  let* tolerance =
    match Hl_domain.Decimal.of_string "0.000000000001" with
    | Ok value -> Ok value
    | Error _ -> invalid "could not construct the SDK precision bound"
  in
  let difference = Hl_domain.Decimal.abs (Hl_domain.Decimal.subtract value rounded) in
  match Hl_domain.Decimal.compare difference tolerance with
  | comparison when comparison >= 0 ->
    invalid "SDK float-to-wire conversion would lose precision"
  | _ -> Ok (Hl_domain.Decimal.to_string rounded)
;;

let sdk_usd_to_int value =
  let* multiplier =
    match Hl_domain.Decimal.of_string "1000000" with
    | Ok value -> Ok value
    | Error _ -> invalid "could not construct the USD precision constant"
  in
  let scaled = Hl_domain.Decimal.multiply value multiplier in
  let* rounded =
    match Hl_domain.Decimal.round_places ~places:0 scaled with
    | Ok value -> Ok value
    | Error Hl_domain.Decimal.Invalid_precision -> invalid "invalid USD precision"
  in
  let* tolerance =
    match Hl_domain.Decimal.of_string "0.001" with
    | Ok value -> Ok value
    | Error _ -> invalid "could not construct the USD rounding tolerance"
  in
  let difference = Hl_domain.Decimal.abs (Hl_domain.Decimal.subtract scaled rounded) in
  match Hl_domain.Decimal.compare difference tolerance with
  | comparison when comparison >= 0 -> invalid "USD value has unsupported precision"
  | _ ->
    (match int_of_string_opt (Hl_domain.Decimal.to_string rounded) with
     | Some amount -> Ok amount
     | None -> invalid "amount_usd is outside the supported range")
;;

let array_field name fields =
  let* value = required name fields in
  match value with
  | `List values -> Ok values
  | _ -> invalid (name ^ " must be an array")
;;

let json_int value =
  match Int64.compare value (Int64.of_int min_int) with
  | below when below < 0 -> `Intlit (Int64.to_string value)
  | _ ->
    (match Int64.compare value (Int64.of_int max_int) with
     | above when above > 0 -> `Intlit (Int64.to_string value)
     | _ -> `Int (Int64.to_int value))
;;

let context_nonce context = json_int context.nonce

let user_action context fields =
  `Assoc
    (fields
     @ [ "hyperliquidChain", `String (Network.chain_name context.network)
       ; "signatureChainId", `String (Network.signature_chain_id context.network)
       ; "nonce", context_nonce context
       ])
;;

let timed_user_action context fields =
  `Assoc
    (fields
     @ [ "hyperliquidChain", `String (Network.chain_name context.network)
       ; "signatureChainId", `String (Network.signature_chain_id context.network)
       ])
;;

let market_details context market =
  match context.market_catalog market with
  | Some (index, size_decimals)
    when index >= 0 && size_decimals >= 0 && size_decimals <= 6 ->
    Ok (index, size_decimals)
  | Some _ -> invalid "market metadata contains a negative index or precision"
  | None -> Error (Unknown_market market)
;;

let market_asset context market =
  let* index, _size_decimals = market_details context market in
  Ok index
;;
