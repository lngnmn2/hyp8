(** A validated order request in the perpetual trading context. *)
type t

(** Builds an order from already parsed domain values. Construction cannot fail:
    positivity and identifier invariants are enforced by the component types. *)
val create
  :  market:Market.t
  -> side:Side.t
  -> quantity:Quantity.t
  -> kind:Order_kind.t
  -> position_effect:Position_effect.t
  -> t

(** The perpetual market named by the order. *)
val market : t -> Market.t

(** The order direction. *)
val side : t -> Side.t

(** The requested base quantity. *)
val quantity : t -> Quantity.t

(** The execution instruction. *)
val kind : t -> Order_kind.t

(** The exposure constraint. *)
val position_effect : t -> Position_effect.t

(** Orders are equal exactly when all five domain facts are equal. *)
val equal : t -> t -> bool

(** Formats an order as a human-readable summary. *)
val pp : Format.formatter -> t -> unit
