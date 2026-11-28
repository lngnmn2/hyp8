(** Ethereum Keccak-256 (legacy Keccak padding, not FIPS SHA3-256). *)
val digest_bytes : bytes -> bytes

val digest : string -> string
