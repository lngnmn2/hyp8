(** A case-sensitive perpetual market name as shown by Hyperliquid metadata. *)

type t

(** Why a market name could not be constructed. *)
type error =
  | Empty
  | Contains_whitespace

(** [of_string name] preserves the supplied spelling and rejects an empty name
    or any whitespace. It does not claim that the exchange currently lists the
    market; that fact belongs to market metadata. *)
val of_string : string -> (t, error) result

(** The exact market name supplied at construction. *)
val to_string : t -> string

(** Case-sensitive market-name equality. *)
val equal : t -> t -> bool

(** Formats a market name using {!to_string}. *)
val pp : Format.formatter -> t -> unit
