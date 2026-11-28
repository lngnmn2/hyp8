(** Whether an order may open exposure or must only reduce existing exposure. *)
type t =
  | May_open_or_close
  | Reduce_only

(** Position-effect equality. *)
val equal : t -> t -> bool

(** Formats the position effect for display. *)
val pp : Format.formatter -> t -> unit
