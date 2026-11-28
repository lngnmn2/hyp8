(** A strictly positive price, denominated in the quote currency per unit. *)

type t

(** Why a price could not be constructed. *)
type error =
  | Decimal_error of Decimal.error
  | Not_positive

(** [of_string text] parses an exact decimal price and rejects zero or negative
    values. *)
val of_string : string -> (t, error) result

(** Canonical decimal spelling. *)
val to_string : t -> string

(** Numeric price ordering. *)
val compare : t -> t -> int

(** Price equality. *)
val equal : t -> t -> bool

(** Formats a price using {!to_string}. *)
val pp : Format.formatter -> t -> unit
