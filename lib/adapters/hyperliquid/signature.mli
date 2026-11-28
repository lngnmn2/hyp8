(** An ECDSA signature supplied by an injected wallet/signing capability. *)
type t

type error =
  | Invalid_r
  | Invalid_s
  | Invalid_v

val create : r:string -> s:string -> v:int -> (t, error) result
val r : t -> string
val s : t -> string
val v : t -> int
val to_json : t -> Yojson.Safe.t
