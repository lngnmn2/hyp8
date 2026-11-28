(** GPG command capability. Implementations receive and return bytes so callers
    never need a plaintext temporary file. *)
module type S = sig
  type error

  val encrypt : path:string -> plaintext:bytes -> (unit, error) result
  val decrypt : path:string -> (bytes, error) result
  val error_to_string : error -> string
end
