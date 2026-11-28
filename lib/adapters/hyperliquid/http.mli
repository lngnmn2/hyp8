(** The only transport capability used by the Hyperliquid adapter. *)
module type S = sig
  type error

  val post
    :  uri:string
    -> path:string
    -> body:Yojson.Safe.t
    -> (Yojson.Safe.t, error) result

  val error_to_string : error -> string
end
