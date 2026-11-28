(** The direction of an order. *)
type t =
  | Buy
  | Sell

(** Why a side word was not recognized. *)
type error = Invalid_word

(** Parses the lowercase words [buy] and [sell]. *)
val of_string : string -> (t, error) result

(** Returns the lowercase command spelling. *)
val to_string : t -> string

(** Side equality. *)
val equal : t -> t -> bool

(** Formats a side using {!to_string}. *)
val pp : Format.formatter -> t -> unit
