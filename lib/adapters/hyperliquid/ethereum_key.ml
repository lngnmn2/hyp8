type t =
  { private_key : bytes
  ; identity : identity
  }

and identity =
  { address : Hl_domain.Wallet.t
  ; public_key : string
  }

type error =
  | Invalid_private_key_format
  | Invalid_private_key_scalar
  | Invalid_expected_address
  | Invalid_expected_public_key
  | Identity_mismatch of string
  | Signing_failure of string

let hex_value = function
  | '0' .. '9' as digit -> Char.code digit - Char.code '0'
  | 'a' .. 'f' as digit -> Char.code digit - Char.code 'a' + 10
  | 'A' .. 'F' as digit -> Char.code digit - Char.code 'A' + 10
  | _ -> -1
;;

let strip_prefix value =
  match String.length value >= 2 && String.sub value 0 2 = "0x" with
  | true -> String.sub value 2 (String.length value - 2)
  | false -> value
;;

let decode_hex ~length value =
  let value = strip_prefix value in
  match String.length value = length * 2 with
  | false -> Error ()
  | true ->
    let output = Bytes.create length in
    let rec decode index =
      match index >= length with
      | true -> Ok output
      | false ->
        let high = hex_value value.[index * 2] in
        let low = hex_value value.[(index * 2) + 1] in
        (match high < 0 || low < 0 with
         | true -> Error ()
         | false ->
           Bytes.set output index (Char.chr ((high lsl 4) lor low));
           decode (index + 1))
    in
    decode 0
;;

let to_hex bytes =
  let alphabet = "0123456789abcdef" in
  let output = Bytes.create (2 * Bytes.length bytes) in
  for index = 0 to Bytes.length bytes - 1 do
    let value = Char.code (Bytes.get bytes index) in
    Bytes.set output (2 * index) alphabet.[value lsr 4];
    Bytes.set output ((2 * index) + 1) alphabet.[value land 0x0f]
  done;
  "0x" ^ Bytes.to_string output
;;

let derive_identity private_key =
  match Secp256k1.public_key ~private_key with
  | Error Secp256k1.Invalid_private_key -> Error Invalid_private_key_scalar
  | Error error -> Error (Signing_failure (Secp256k1.error_to_string error))
  | Ok public_key_bytes ->
    (match
       Bytes.length public_key_bytes = 65 && Bytes.get public_key_bytes 0 = '\004'
     with
     | false -> Error (Signing_failure "libsecp256k1 returned a malformed public key")
     | true ->
       let public_key_body = Bytes.sub public_key_bytes 1 64 in
       let address_digest = Keccak256.digest_bytes public_key_body in
       let address_hex =
         to_hex (Bytes.sub address_digest 12 20) |> String.lowercase_ascii
       in
       (match Hl_domain.Wallet.of_string address_hex with
        | Error _ -> Error (Signing_failure "could not construct the derived EVM address")
        | Ok address -> Ok { address; public_key = to_hex public_key_bytes }))
;;

let of_private_key_hex private_key_hex =
  match decode_hex ~length:32 private_key_hex with
  | Error () -> Error Invalid_private_key_format
  | Ok private_key ->
    (match derive_identity private_key with
     | Error error ->
       Bytes.fill private_key 0 (Bytes.length private_key) '\000';
       Error error
     | Ok identity ->
       let key = { private_key; identity } in
       Gc.finalise
         (fun key -> Bytes.fill key.private_key 0 (Bytes.length key.private_key) '\000')
         key;
       Ok key)
;;

let identity key = key.identity

let normalize_address value =
  match Hl_domain.Wallet.of_string value with
  | Ok address -> Ok (Hl_domain.Wallet.to_string address)
  | Error _ -> Error Invalid_expected_address
;;

let normalize_public_key value =
  match decode_hex ~length:65 value with
  | Ok bytes when Bytes.get bytes 0 = '\004' -> Ok (to_hex bytes)
  | _ -> Error Invalid_expected_public_key
;;

let matches key ~expected_address ~expected_public_key =
  match normalize_address expected_address, normalize_public_key expected_public_key with
  | Error error, _ | _, Error error -> Error error
  | Ok expected_address, Ok expected_public_key ->
    let actual_address = Hl_domain.Wallet.to_string key.identity.address in
    (match String.equal expected_address actual_address with
     | false ->
       Error (Identity_mismatch "derived address does not match the expected address")
     | true ->
       (match String.equal expected_public_key key.identity.public_key with
        | false ->
          Error
            (Identity_mismatch "derived public key does not match the expected public key")
        | true -> Ok ()))
;;

let sign_digest key digest =
  match Secp256k1.sign ~private_key:key.private_key ~digest with
  | Error error -> Error (Signing_failure (Secp256k1.error_to_string error))
  | Ok signature ->
    (match Secp256k1.recover_public_key ~digest signature with
     | Error error -> Error (Signing_failure (Secp256k1.error_to_string error))
     | Ok recovered_public_key ->
       (match decode_hex ~length:65 key.identity.public_key with
        | Error () -> Error (Signing_failure "stored public key is malformed")
        | Ok expected_public_key
          when not (Bytes.equal recovered_public_key expected_public_key) ->
          Error (Signing_failure "signature recovery did not match the stored key")
        | Ok _ ->
          (match
             Signature.create
               ~r:(Secp256k1.r signature)
               ~s:(Secp256k1.s signature)
               ~v:(Secp256k1.v signature)
           with
           | Ok signature -> Ok signature
           | Error _ ->
             Error (Signing_failure "libsecp256k1 returned an invalid ECDSA signature"))))
;;

let self_test key =
  let digest =
    Keccak256.digest_bytes (Bytes.of_string "Hyperliquid signer startup self-test v1")
  in
  match sign_digest key digest with
  | Error error -> Error error
  | Ok _ -> Ok ()
;;

let error_to_string = function
  | Invalid_private_key_format -> "private key must be exactly 32 hexadecimal bytes"
  | Invalid_private_key_scalar -> "private key is not a valid secp256k1 scalar"
  | Invalid_expected_address ->
    "expected address must be a 20-byte 0x-prefixed hexadecimal address"
  | Invalid_expected_public_key ->
    "expected public key must be a 65-byte uncompressed 0x04-prefixed key"
  | Identity_mismatch message -> message
  | Signing_failure message -> message
;;
