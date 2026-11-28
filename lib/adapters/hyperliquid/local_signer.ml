module type Store = sig
  type error

  val load : path:string -> report:(string -> unit) -> (Ethereum_key.t, error) result
  val error_to_string : error -> string
end

module Make (Store : Store) = struct
  type error =
    | Key_load_failure of string
    | Signer_self_test_failure of string
    | Not_initialized
    | Signing_failure of string

  let active_key = ref None

  let preflight ~path ~report =
    active_key := None;
    match Store.load ~path ~report with
    | Error error -> Error (Key_load_failure (Store.error_to_string error))
    | Ok key ->
      report "running a sign-and-recover self-test with the loaded key";
      (match Ethereum_key.self_test key with
       | Error error ->
         Error (Signer_self_test_failure (Ethereum_key.error_to_string error))
       | Ok () ->
         active_key := Some key;
         report "all key, address, public-key, and signing checks passed";
         Ok ())
  ;;

  let sign ~network ~nonce ~vault_address ~expires_after ~action =
    match !active_key with
    | None -> Error Not_initialized
    | Some key ->
      (match
         Hyperliquid_signing.digest ~network ~nonce ~vault_address ~expires_after ~action
       with
       | Error error ->
         Error (Signing_failure (Hyperliquid_signing.error_to_string error))
       | Ok digest ->
         (match Ethereum_key.sign_digest key digest with
          | Ok signature -> Ok signature
          | Error error -> Error (Signing_failure (Ethereum_key.error_to_string error))))
  ;;

  let error_to_string = function
    | Key_load_failure message -> "key preflight: " ^ message
    | Signer_self_test_failure message -> "signer self-test: " ^ message
    | Not_initialized -> "signer has not passed startup preflight"
    | Signing_failure message -> "signer: " ^ message
  ;;
end
