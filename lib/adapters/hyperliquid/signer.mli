(** An injected signing capability. Implementations may use a hardware wallet,
    remote signer, or a separately audited key service. The adapter does not
    store or derive private keys. *)
module type S = sig
  type error

  val sign
    :  network:Network.t
    -> nonce:int64
    -> vault_address:string option
    -> expires_after:int64 option
    -> action:Yojson.Safe.t
    -> (Signature.t, error) result

  val error_to_string : error -> string
end
