(** Narrow recoverable ECDSA interface backed by libsecp256k1. *)
type error =
  | Invalid_private_key
  | Invalid_digest
  | Invalid_signature
  | Unsupported_recovery_id of int
  | Backend_unavailable of string

type signature

val public_key : private_key:bytes -> (bytes, error) result
val sign : private_key:bytes -> digest:bytes -> (signature, error) result
val recover_public_key : digest:bytes -> signature -> (bytes, error) result
val r : signature -> string
val s : signature -> string
val v : signature -> int
val error_to_string : error -> string
