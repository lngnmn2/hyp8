let default_path = "key.txt.gpg"

module Make (Gpg : Gpg.S) = struct
  type error =
    | Gpg_failure of string
    | Invalid_record of string
    | Key_failure of string

  let string_field name = function
    | `Assoc fields ->
      (match List.assoc_opt name fields with
       | Some (`String value) -> Ok value
       | _ -> Error (Invalid_record ("missing or invalid " ^ name)))
    | _ -> Error (Invalid_record "key record must be an object")
  ;;

  let canonical_private_key value =
    let value =
      match String.length value >= 2 && String.sub value 0 2 = "0x" with
      | true -> String.sub value 2 (String.length value - 2)
      | false -> value
    in
    let is_hex = function
      | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
      | _ -> false
    in
    let rec check index =
      match index >= String.length value with
      | true -> true
      | false -> is_hex value.[index] && check (index + 1)
    in
    match String.length value = 64 && check 0 with
    | true -> Ok ("0x" ^ String.lowercase_ascii value)
    | false -> Error (Key_failure "private key must contain exactly 32 hexadecimal bytes")
  ;;

  let record_json ~private_key identity =
    `Assoc
      [ "version", `Int 1
      ; "private_key", `String private_key
      ; "address", `String (Hl_domain.Wallet.to_string identity.Ethereum_key.address)
      ; "public_key", `String identity.Ethereum_key.public_key
      ]
  ;;

  let store ~path ~private_key_hex ~expected_address ~expected_public_key =
    match canonical_private_key private_key_hex with
    | Error error -> Error error
    | Ok private_key_hex ->
      (match Ethereum_key.of_private_key_hex private_key_hex with
       | Error error -> Error (Key_failure (Ethereum_key.error_to_string error))
       | Ok key ->
         (match Ethereum_key.matches key ~expected_address ~expected_public_key with
          | Error error -> Error (Key_failure (Ethereum_key.error_to_string error))
          | Ok () ->
            (match Ethereum_key.self_test key with
             | Error error -> Error (Key_failure (Ethereum_key.error_to_string error))
             | Ok () ->
               let identity = Ethereum_key.identity key in
               let plaintext =
                 record_json ~private_key:private_key_hex identity
                 |> Yojson.Safe.to_string
                 |> Bytes.of_string
               in
               let stored =
                 Fun.protect
                   ~finally:(fun () ->
                     Bytes.fill plaintext 0 (Bytes.length plaintext) '\000')
                   (fun () -> Gpg.encrypt ~path ~plaintext)
               in
               (match stored with
                | Error error -> Error (Gpg_failure (Gpg.error_to_string error))
                | Ok () -> Ok identity))))
  ;;

  let decode_record plaintext =
    let json =
      try Ok (Yojson.Safe.from_string (Bytes.to_string plaintext)) with
      | _ -> Error (Invalid_record "decrypted key record is not valid JSON")
    in
    Bytes.fill plaintext 0 (Bytes.length plaintext) '\000';
    match json with
    | Error error -> Error error
    | Ok (`Assoc fields as record) ->
      (match List.assoc_opt "version" fields with
       | Some (`Int 1) ->
         (match string_field "private_key" record with
          | Error error -> Error error
          | Ok private_key ->
            (match canonical_private_key private_key with
             | Error (Key_failure message) -> Error (Invalid_record message)
             | Error _ -> Error (Invalid_record "invalid private key encoding")
             | Ok private_key ->
               (match string_field "address" record, string_field "public_key" record with
                | Ok address, Ok public_key -> Ok (private_key, address, public_key)
                | Error error, _ | _, Error error -> Error error)))
       | Some _ -> Error (Invalid_record "unsupported key record version")
       | None -> Error (Invalid_record "key record has no version"))
    | Ok _ -> Error (Invalid_record "decrypted key record must be an object")
  ;;

  let load ~path ~report =
    report "decrypting the GPG key file and checking its integrity";
    match Gpg.decrypt ~path with
    | Error error -> Error (Gpg_failure (Gpg.error_to_string error))
    | Ok plaintext ->
      (match decode_record plaintext with
       | Error error -> Error error
       | Ok (private_key_hex, expected_address, expected_public_key) ->
         report "checking the encrypted key record format";
         report
           "validating the private scalar and deriving the public key and account address";
         (match Ethereum_key.of_private_key_hex private_key_hex with
          | Error error -> Error (Key_failure (Ethereum_key.error_to_string error))
          | Ok key ->
            (match Ethereum_key.matches key ~expected_address ~expected_public_key with
             | Error error -> Error (Key_failure (Ethereum_key.error_to_string error))
             | Ok () ->
               report
                 "matching the derived public key and address against encrypted metadata";
               Ok key)))
  ;;

  let error_to_string = function
    | Gpg_failure message -> "gpg: " ^ message
    | Invalid_record message -> "key record: " ^ message
    | Key_failure message -> "key validation: " ^ message
  ;;
end
