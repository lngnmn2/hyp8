(** A strictly positive order quantity, denominated in the market's base unit. *)

type t

(** Why a quantity could not be constructed. *)
type error =
  | Decimal_error of Decimal.error
  | Not_positive

(** [of_string text] parses an exact decimal quantity and rejects zero or
    negative values. *)
val of_string : string -> (t, error) result

(** Canonical decimal spelling. *)
val to_string : t -> string

(** Numeric quantity ordering. *)
val compare : t -> t -> int

(** Quantity equality. *)
val equal : t -> t -> bool

(** Formats a quantity using {!to_string}. *)
val pp : Format.formatter -> t -> unit
