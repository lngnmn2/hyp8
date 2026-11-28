(** Read-only /info requests supported by the assistant. *)
type t

type error =
  | Unknown_query of string
  | Invalid_request of string

val of_sdk_call : name:string -> request:Yojson.Safe.t -> (t, error) result
val path : t -> string
val to_json : t -> Yojson.Safe.t
