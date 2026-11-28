(** The minimal EIP-712 encoder used by Hyperliquid's two signing schemes. *)
type field_kind =
  | String
  | Address
  | Boolean
  | Uint64
  | Uint256
  | Bytes32

type field =
  { name : string
  ; kind : field_kind
  }

type error =
  | Missing_field of string
  | Invalid_field of string
  | Invalid_domain

val struct_hash : type_name:string -> field list -> Yojson.Safe.t -> (bytes, error) result
val encode_type : string -> field list -> string
val encode_value : field -> Yojson.Safe.t -> (bytes, error) result

val digest
  :  domain_name:string
  -> chain_id:Z.t
  -> primary_type:string
  -> fields:field list
  -> message:Yojson.Safe.t
  -> (bytes, error) result

val error_to_string : error -> string
