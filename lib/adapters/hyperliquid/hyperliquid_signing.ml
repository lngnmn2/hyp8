type error =
  | Invalid_action of string
  | Invalid_nonce
  | Invalid_vault_address
  | Invalid_expiration
  | Messagepack_failure of string
  | Typed_data_failure of string

let string name = { Typed_data.name; kind = Typed_data.String }
let address name = { Typed_data.name; kind = Typed_data.Address }
let boolean name = { Typed_data.name; kind = Typed_data.Boolean }
let uint64 name = { Typed_data.name; kind = Typed_data.Uint64 }
let bytes32 name = { Typed_data.name; kind = Typed_data.Bytes32 }

let hex_of_bytes bytes =
  let alphabet = "0123456789abcdef" in
  let output = Bytes.create ((2 * Bytes.length bytes) + 2) in
  Bytes.blit_string "0x" 0 output 0 2;
  for index = 0 to Bytes.length bytes - 1 do
    let byte_value = Char.code (Bytes.get bytes index) in
    Bytes.set output ((2 * index) + 2) alphabet.[byte_value lsr 4];
    Bytes.set output ((2 * index) + 3) alphabet.[byte_value land 0x0f]
  done;
  Bytes.to_string output
;;

let signed_fields action_type =
  match action_type with
  | "approveAgent" ->
    Some
      ( "HyperliquidTransaction:ApproveAgent"
      , [ string "hyperliquidChain"
        ; address "agentAddress"
        ; string "agentName"
        ; uint64 "nonce"
        ] )
  | "approveBuilderFee" ->
    Some
      ( "HyperliquidTransaction:ApproveBuilderFee"
      , [ string "hyperliquidChain"
        ; string "maxFeeRate"
        ; address "builder"
        ; uint64 "nonce"
        ] )
  | "convertToMultiSigUser" ->
    Some
      ( "HyperliquidTransaction:ConvertToMultiSigUser"
      , [ string "hyperliquidChain"; string "signers"; uint64 "nonce" ] )
  | "sendAsset" ->
    Some
      ( "HyperliquidTransaction:SendAsset"
      , [ string "hyperliquidChain"
        ; string "destination"
        ; string "sourceDex"
        ; string "destinationDex"
        ; string "token"
        ; string "amount"
        ; string "fromSubAccount"
        ; uint64 "nonce"
        ] )
  | "spotSend" ->
    Some
      ( "HyperliquidTransaction:SpotSend"
      , [ string "hyperliquidChain"
        ; string "destination"
        ; string "token"
        ; string "amount"
        ; uint64 "time"
        ] )
  | "tokenDelegate" ->
    Some
      ( "HyperliquidTransaction:TokenDelegate"
      , [ string "hyperliquidChain"
        ; address "validator"
        ; uint64 "wei"
        ; boolean "isUndelegate"
        ; uint64 "nonce"
        ] )
  | "userDexAbstraction" ->
    Some
      ( "HyperliquidTransaction:UserDexAbstraction"
      , [ string "hyperliquidChain"; address "user"; boolean "enabled"; uint64 "nonce" ]
      )
  | "userSetAbstraction" ->
    Some
      ( "HyperliquidTransaction:UserSetAbstraction"
      , [ string "hyperliquidChain"
        ; address "user"
        ; string "abstraction"
        ; uint64 "nonce"
        ] )
  | "usdClassTransfer" ->
    Some
      ( "HyperliquidTransaction:UsdClassTransfer"
      , [ string "hyperliquidChain"; string "amount"; boolean "toPerp"; uint64 "nonce" ]
      )
  | "usdSend" ->
    Some
      ( "HyperliquidTransaction:UsdSend"
      , [ string "hyperliquidChain"
        ; string "destination"
        ; string "amount"
        ; uint64 "time"
        ] )
  | "withdraw3" ->
    Some
      ( "HyperliquidTransaction:Withdraw"
      , [ string "hyperliquidChain"
        ; string "destination"
        ; string "amount"
        ; uint64 "time"
        ] )
  | _ -> None
;;

let byte buffer value = Buffer.add_char buffer (Char.chr (value land 0xff))

let uint64_be buffer value =
  match value < 0L with
  | true -> Error Invalid_nonce
  | false ->
    for index = 7 downto 0 do
      let byte_value =
        Int64.shift_right_logical value (8 * index) |> Int64.logand 0xffL |> Int64.to_int
      in
      byte buffer byte_value
    done;
    Ok ()
;;

let address_bytes value =
  let value =
    match String.length value >= 2 && String.sub value 0 2 = "0x" with
    | true -> String.sub value 2 (String.length value - 2)
    | false -> value
  in
  match String.length value = 40 with
  | false -> Error Invalid_vault_address
  | true ->
    let output = Bytes.create 20 in
    let digit = function
      | '0' .. '9' as character -> Char.code character - Char.code '0'
      | 'a' .. 'f' as character -> Char.code character - Char.code 'a' + 10
      | 'A' .. 'F' as character -> Char.code character - Char.code 'A' + 10
      | _ -> -1
    in
    let rec decode index =
      match index >= 20 with
      | true -> Ok output
      | false ->
        let high = digit value.[index * 2] in
        let low = digit value.[(index * 2) + 1] in
        (match high < 0 || low < 0 with
         | true -> Error Invalid_vault_address
         | false ->
           Bytes.set output index (Char.chr ((high lsl 4) lor low));
           decode (index + 1))
    in
    decode 0
;;

let rec append_action_hash_fields ~nonce ~vault_address ~expires_after buffer =
  match uint64_be buffer nonce with
  | Error error -> Error error
  | Ok () ->
    (match vault_address with
     | None ->
       byte buffer 0;
       append_expiration expires_after buffer
     | Some address ->
       (match address_bytes address with
        | Error error -> Error error
        | Ok address ->
          byte buffer 1;
          Buffer.add_bytes buffer address;
          append_expiration expires_after buffer))

and append_expiration expires_after buffer =
  match expires_after with
  | None -> Ok ()
  | Some expiration when expiration < 0L -> Error Invalid_expiration
  | Some expiration ->
    byte buffer 0;
    uint64_be buffer expiration
;;

let action_hash ~nonce ~vault_address ~expires_after action =
  match Msgpack.encode action with
  | Error error -> Error (Messagepack_failure (Msgpack.error_to_string error))
  | Ok encoded ->
    let buffer = Buffer.create (Bytes.length encoded + 64) in
    Buffer.add_bytes buffer encoded;
    (match append_action_hash_fields ~nonce ~vault_address ~expires_after buffer with
     | Error error -> Error error
     | Ok () -> Ok (Keccak256.digest (Buffer.contents buffer) |> Bytes.of_string))
;;

let require_action_object = function
  | `Assoc fields -> Ok fields
  | _ -> Error (Invalid_action "action must be an object")
;;

let action_type action =
  match require_action_object action with
  | Error error -> Error error
  | Ok fields ->
    (match List.assoc_opt "type" fields with
     | Some (`String value) -> Ok value
     | _ -> Error (Invalid_action "action.type must be a string"))
;;

let typed_digest ~domain_name ~chain_id ~primary_type ~fields ~message =
  match Typed_data.digest ~domain_name ~chain_id ~primary_type ~fields ~message with
  | Ok digest -> Ok digest
  | Error error -> Error (Typed_data_failure (Typed_data.error_to_string error))
;;

let user_signed_digest ~primary_type ~fields ~message =
  typed_digest
    ~domain_name:"HyperliquidSignTransaction"
    ~chain_id:(Z.of_int 421614)
    ~primary_type
    ~fields
    ~message
;;

let user_signed_digest_for_action ~network ~primary_type ~fields ~action =
  let message =
    match action with
    | `Assoc original_fields ->
      let with_network =
        List.map
          (fun (name, value) ->
             match name with
             | "hyperliquidChain" -> name, `String (Network.chain_name network)
             | "signatureChainId" -> name, `String (Network.signature_chain_id network)
             | _ -> name, value)
          original_fields
      in
      (match List.mem_assoc "hyperliquidChain" with_network with
       | true -> `Assoc with_network
       | false ->
         `Assoc
           (with_network @ [ "hyperliquidChain", `String (Network.chain_name network) ]))
    | value -> value
  in
  user_signed_digest ~primary_type ~fields ~message
;;

let without_type action =
  match require_action_object action with
  | Error error -> Error error
  | Ok fields ->
    (match List.mem_assoc "type" fields with
     | true ->
       Ok (`Assoc (List.filter (fun (name, _) -> not (String.equal name "type")) fields))
     | false -> Error (Invalid_action "multiSig action has no type tag"))
;;

let multi_sig_digest ~network ~nonce ~vault_address ~expires_after action =
  match without_type action with
  | Error error -> Error error
  | Ok action_without_type ->
    (match action_hash ~nonce ~vault_address ~expires_after action_without_type with
     | Error error -> Error error
     | Ok hash ->
       let message =
         `Assoc
           [ "hyperliquidChain", `String (Network.chain_name network)
           ; "multiSigActionHash", `String (hex_of_bytes hash)
           ; "nonce", `Intlit (Int64.to_string nonce)
           ]
       in
       typed_digest
         ~domain_name:"HyperliquidSignTransaction"
         ~chain_id:(Z.of_int 421614)
         ~primary_type:"HyperliquidTransaction:SendMultiSig"
         ~fields:
           [ string "hyperliquidChain"; bytes32 "multiSigActionHash"; uint64 "nonce" ]
         ~message)
;;

let l1_digest ~network ~nonce ~vault_address ~expires_after action =
  match action_hash ~nonce ~vault_address ~expires_after action with
  | Error error -> Error error
  | Ok connection_id ->
    let message =
      `Assoc
        [ ( "source"
          , `String
              (match network with
               | Network.Mainnet -> "a"
               | Network.Testnet -> "b") )
        ; "connectionId", `String (hex_of_bytes connection_id)
        ]
    in
    typed_digest
      ~domain_name:"Exchange"
      ~chain_id:(Z.of_int 1337)
      ~primary_type:"Agent"
      ~fields:[ string "source"; bytes32 "connectionId" ]
      ~message
;;

let digest ~network ~nonce ~vault_address ~expires_after ~action =
  match nonce < 0L with
  | true -> Error Invalid_nonce
  | false ->
    (match action_type action with
     | Error error -> Error error
     | Ok "multiSig" ->
       multi_sig_digest ~network ~nonce ~vault_address ~expires_after action
     | Ok action_type ->
       (match signed_fields action_type with
        | Some (primary_type, fields) ->
          user_signed_digest_for_action ~network ~primary_type ~fields ~action
        | None -> l1_digest ~network ~nonce ~vault_address ~expires_after action))
;;

let error_to_string = function
  | Invalid_action message -> message
  | Invalid_nonce -> "nonce must be a non-negative uint64 value"
  | Invalid_vault_address -> "vault address must be a 20-byte hexadecimal address"
  | Invalid_expiration -> "expiration must be a non-negative uint64 value"
  | Messagepack_failure message -> message
  | Typed_data_failure message -> message
;;
