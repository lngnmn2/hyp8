(** The signed outer envelope sent to /exchange. *)
type t

val create
  :  action:Yojson.Safe.t
  -> nonce:int64
  -> signature:Signature.t
  -> vault_address:string option
  -> expires_after:int64 option
  -> t

val path : t -> string
val payload : t -> Yojson.Safe.t
