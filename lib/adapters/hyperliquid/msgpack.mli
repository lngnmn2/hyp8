(** Canonical MessagePack encoding used by the official Hyperliquid SDK action
    hash. Map insertion order is preserved. *)
type error =
  | Unsupported_value of string
  | Integer_out_of_range

val encode : Yojson.Safe.t -> (bytes, error) result
val error_to_string : error -> string
