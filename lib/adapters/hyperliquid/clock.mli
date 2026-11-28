(** Current time in Unix milliseconds, injected at the effect boundary. *)
module type S = sig
  type error

  val now_ms : unit -> (int64, error) result
  val error_to_string : error -> string
end
