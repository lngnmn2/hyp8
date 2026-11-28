(** Decode the SDK-compatible /info requests into domain read models. *)
module type Config = sig
  val network : Network.t
end

module Make (Http : Http.S) (Config : Config) : Hl_ports.Read_queries.S
