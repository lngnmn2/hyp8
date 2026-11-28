(** Exact finite base-10 decimal values.

    Values are parsed without passing through binary floating point. The text
    grammar is an optional sign, one or more integral digits, and an optional
    decimal point followed by one or more fractional digits. Whitespace and
    exponent notation are not accepted. *)

type t

(** The sign of a decimal. *)
type sign =
  | Negative
  | Zero
  | Positive

(** Why decimal text could not be parsed. *)
type error =
  | Empty
  | Invalid_syntax

type rounding_error = Invalid_precision

(** [of_string text] parses a finite decimal exactly.

    Leading plus signs, leading zeroes, and trailing fractional zeroes are
    accepted. The returned value is canonical. *)
val of_string : string -> (t, error) result

(** [to_string value] returns the canonical decimal spelling.

    For every [value], [of_string (to_string value)] returns [Ok value]. *)
val to_string : t -> string

(** The sign of [value]. *)
val sign : t -> sign

(** Exact numeric ordering. [compare left right = 0] iff [equal left right]. *)
val compare : t -> t -> int

(** Exact decimal equality. *)
val equal : t -> t -> bool

(** Exact decimal addition and multiplication. *)
val add : t -> t -> t

val subtract : t -> t -> t
val multiply : t -> t -> t
val abs : t -> t
val negate : t -> t

(** Round to a number of significant decimal digits using ties-to-even. *)
val round_significant : digits:int -> t -> (t, rounding_error) result

(** Round to a number of fractional decimal places using ties-to-even. *)
val round_places : places:int -> t -> (t, rounding_error) result

(** Formats a decimal using {!to_string}. *)
val pp : Format.formatter -> t -> unit
