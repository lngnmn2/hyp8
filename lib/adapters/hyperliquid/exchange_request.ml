type t = { payload_value : Yojson.Safe.t }

let int_json value =
  match Int64.compare value (Int64.of_int min_int) with
  | below when below < 0 -> `Intlit (Int64.to_string value)
  | _ ->
    (match Int64.compare value (Int64.of_int max_int) with
     | above when above > 0 -> `Intlit (Int64.to_string value)
     | _ -> `Int (Int64.to_int value))
;;

let create ~action ~nonce ~signature ~vault_address ~expires_after =
  let vault_address =
    match action with
    | `Assoc fields ->
      (match List.assoc_opt "type" fields with
       | Some (`String ("usdClassTransfer" | "sendAsset")) -> None
       | _ -> vault_address)
    | _ -> vault_address
  in
  { payload_value =
      `Assoc
        [ "action", action
        ; "nonce", int_json nonce
        ; "signature", Signature.to_json signature
        ; ( "vaultAddress"
          , match vault_address with
            | None -> `Null
            | Some address -> `String address )
        ; ( "expiresAfter"
          , match expires_after with
            | None -> `Null
            | Some time -> int_json time )
        ]
  }
;;

let path _request = "/exchange"
let payload request = request.payload_value
