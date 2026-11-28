(** Exchange operations encoded in Hyperliquid's /exchange wire format.

    Values can only be made by validating a named SDK call and its arguments.
    The accepted names are pinned to the trading, wallet, and account surface
    listed in [docs/sdk-compatibility.md]. *)
type t

type market_catalog = Exchange_action_common.market_catalog

type context = Exchange_action_common.context =
  { network : Network.t
  ; wallet_address : Hl_domain.Wallet.t
  ; vault_address : string option
  ; nonce : int64
  ; market_catalog : market_catalog
  }

type error = Exchange_action_common.error =
  | Unknown_operation of string
  | Invalid_request of string
  | Unknown_market of string

val of_sdk_call
  :  context:context
  -> name:string
  -> request:Yojson.Safe.t
  -> (t, error) result

val to_json : t -> Yojson.Safe.t
