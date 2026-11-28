(** A process-local signing capability. [preflight] decrypts and validates the
    external key before [sign] becomes available. *)
module type Store = sig
  type error

  val load : path:string -> report:(string -> unit) -> (Ethereum_key.t, error) result
  val error_to_string : error -> string
end

module Make (Store : Store) : sig
  type error =
    | Key_load_failure of string
    | Signer_self_test_failure of string
    | Not_initialized
    | Signing_failure of string

  val preflight : path:string -> report:(string -> unit) -> (unit, error) result

  include Signer.S with type error := error
end
