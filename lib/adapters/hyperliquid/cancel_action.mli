(** Wire encoder for order cancellation and scheduled cancellation actions. *)
val of_call
  :  context:Exchange_action_common.context
  -> name:string
  -> request:Yojson.Safe.t
  -> (Yojson.Safe.t, Exchange_action_common.error) result
