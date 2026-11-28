(** Shared, validated protocol context and JSON boundary decoders for exchange
    action encoders. *)
type market_catalog = string -> (int * int) option

type context =
  { network : Network.t
  ; wallet_address : Hl_domain.Wallet.t
  ; vault_address : string option
  ; nonce : int64
  ; market_catalog : market_catalog
  }

type error =
  | Unknown_operation of string
  | Invalid_request of string
  | Unknown_market of string

val invalid : string -> ('a, error) result
val object_fields : Yojson.Safe.t -> ((string * Yojson.Safe.t) list, error) result
val field : string -> (string * Yojson.Safe.t) list -> Yojson.Safe.t option
val required : string -> (string * Yojson.Safe.t) list -> (Yojson.Safe.t, error) result
val string_value : Yojson.Safe.t -> (string, error) result
val bool_value : Yojson.Safe.t -> (bool, error) result
val int_value : Yojson.Safe.t -> (int, error) result
val string_field : string -> (string * Yojson.Safe.t) list -> (string, error) result
val bool_field : string -> (string * Yojson.Safe.t) list -> (bool, error) result
val int_field : string -> (string * Yojson.Safe.t) list -> (int, error) result
val decimal_field : string -> (string * Yojson.Safe.t) list -> (string, error) result

val array_field
  :  string
  -> (string * Yojson.Safe.t) list
  -> (Yojson.Safe.t list, error) result

val sdk_float_to_wire : string -> (string, error) result
val sdk_usd_to_int : Hl_domain.Decimal.t -> (int, error) result
val context_nonce : context -> Yojson.Safe.t
val user_action : context -> (string * Yojson.Safe.t) list -> Yojson.Safe.t
val timed_user_action : context -> (string * Yojson.Safe.t) list -> Yojson.Safe.t
val market_details : context -> string -> (int * int, error) result
val market_asset : context -> string -> (int, error) result
