(** How a limit order behaves when it first reaches the order book. *)
type t =
  | Gtc
  | Ioc
  | Alo

(** Why a time-in-force word was not recognized. *)
type error = Invalid_word

(** Parses [gtc] (good til canceled), [ioc] (immediate or cancel), or [alo]
    (add liquidity only). *)
val of_string : string -> (t, error) result

(** Returns the lowercase command spelling. *)
val to_string : t -> string

(** Time-in-force equality. *)
val equal : t -> t -> bool

(** Formats a time-in-force value using {!to_string}. *)
val pp : Format.formatter -> t -> unit
