(** Encrypted at-rest key record management. The record contains a private
    scalar plus its expected EVM address and full uncompressed public key. *)
val default_path : string

module Make (Gpg : Gpg.S) : sig
  type error =
    | Gpg_failure of string
    | Invalid_record of string
    | Key_failure of string

  val store
    :  path:string
    -> private_key_hex:string
    -> expected_address:string
    -> expected_public_key:string
    -> (Ethereum_key.identity, error) result

  val load : path:string -> report:(string -> unit) -> (Ethereum_key.t, error) result
  val error_to_string : error -> string
end
