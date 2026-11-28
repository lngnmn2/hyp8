(** The outcome of interpreting an order request. *)
type outcome =
  | Previewed
  | Submitted

(** Expected failures from an order-submission capability. *)
type error =
  | Clock_unavailable
  | Signer_unavailable
  | Transport_unavailable
  | Market_data_unavailable
  | Unknown_market
  | Exchange_rejected
  | Invalid_exchange_response

(** Required ability to handle a validated order.

    [Submitted] means the venue returned a successful submission response; it
    does not mean the order filled. [Previewed] means no order was sent to a
    venue. Implementations may perform I/O and must report expected failures as
    values. *)
module type S = sig
  (** [submit order] interprets one order request. *)
  val submit : Hl_domain.Order.t -> (outcome, error) result
end

(** Formats an expected failure without exposing adapter details. *)
val error_to_string : error -> string
