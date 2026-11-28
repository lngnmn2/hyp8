(** Pure Hyperliquid signing-digest construction, matched to the official
    Python SDK's L1 and user-signed action schemes. *)
type error =
  | Invalid_action of string
  | Invalid_nonce
  | Invalid_vault_address
  | Invalid_expiration
  | Messagepack_failure of string
  | Typed_data_failure of string

val action_hash
  :  nonce:int64
  -> vault_address:string option
  -> expires_after:int64 option
  -> Yojson.Safe.t
  -> (bytes, error) result

val digest
  :  network:Network.t
  -> nonce:int64
  -> vault_address:string option
  -> expires_after:int64 option
  -> action:Yojson.Safe.t
  -> (bytes, error) result

val error_to_string : error -> string
