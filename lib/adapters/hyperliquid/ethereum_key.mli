(** Validated secp256k1 key material with its derived EVM identity. The private
    scalar is retained only behind this abstract interface. *)
type t

type identity =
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

val of_private_key_hex : string -> (t, error) result
val identity : t -> identity

val matches
  :  t
  -> expected_address:string
  -> expected_public_key:string
  -> (unit, error) result

val sign_digest : t -> bytes -> (Signature.t, error) result
val self_test : t -> (unit, error) result
val error_to_string : error -> string
