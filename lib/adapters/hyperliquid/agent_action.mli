(** Wire encoder for delegated signer and multi-signature account actions. *)
val of_call
  :  context:Exchange_action_common.context
  -> name:string
  -> request:Yojson.Safe.t
  -> (Yojson.Safe.t, Exchange_action_common.error) result
