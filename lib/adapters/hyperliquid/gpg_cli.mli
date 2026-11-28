(** GPG symmetric encryption/decryption adapter using direct process execution
    (no shell). Passphrases are handled by GPG's configured pinentry. *)
type error =
  | Process_start_failure of string
  | Process_failure of string
  | Output_limit_exceeded
  | File_failure of string

val encrypt : path:string -> plaintext:bytes -> (unit, error) result
val decrypt : path:string -> (bytes, error) result
val error_to_string : error -> string
