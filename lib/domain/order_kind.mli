(** The execution instruction attached to an order.

    A market order requests immediate execution. A limit order includes its
    maximum buy or minimum sell price and the exchange time-in-force rule. *)
type t =
  | Market
  | Limit of
      { price : Price.t
      ; time_in_force : Time_in_force.t
      }

(** Order-kind equality. *)
val equal : t -> t -> bool

(** Formats the order kind for display. *)
val pp : Format.formatter -> t -> unit
