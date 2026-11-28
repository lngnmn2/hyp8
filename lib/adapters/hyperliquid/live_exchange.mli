(** Build a live exchange client from injected transport, signer, and clock
    capabilities. *)
module Make (Http : Http.S) (Signer : Signer.S) (Clock : Clock.S) : sig
  type error =
    | Action_failure of Exchange_action.error
    | Clock_failure of string
    | Signing_failure of string
    | Transport_failure of string

  val execute
    :  network:Network.t
    -> ?vault_address:string
    -> ?expires_after:int64
    -> Exchange_action.t
    -> (Yojson.Safe.t, error) result

  (** Build and submit a named SDK-compatible exchange call with one injected
      nonce shared by the action, signature, and outer request. *)
  val execute_sdk_call
    :  network:Network.t
    -> wallet_address:Hl_domain.Wallet.t
    -> ?vault_address:string
    -> ?expires_after:int64
    -> market_catalog:Exchange_action.market_catalog
    -> name:string
    -> request:Yojson.Safe.t
    -> unit
    -> (Yojson.Safe.t, error) result

  val query : network:Network.t -> Info_query.t -> (Yojson.Safe.t, error) result
  val error_to_string : error -> string
end
