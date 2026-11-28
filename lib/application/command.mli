(** A request understood by the interactive trading session. *)
type t =
  | Help
  | Quit
  | Place_order of Hl_domain.Order.t
  | Show_wallet of Hl_domain.Wallet.t
  | Show_account of Hl_domain.Wallet.t
  | Show_pair of Hl_domain.Market.t

(** Why terminal input could not be translated to a command. *)
type error =
  | Empty_input
  | Unknown_command of string
  | Invalid_syntax
  | Invalid_side of Hl_domain.Side.error
  | Invalid_market of Hl_domain.Market.error
  | Invalid_quantity of Hl_domain.Quantity.error
  | Invalid_price of Hl_domain.Price.error
  | Invalid_time_in_force of Hl_domain.Time_in_force.error
  | Invalid_wallet of Hl_domain.Wallet.error

(** Command equality, including the complete order for [Place_order]. *)
val equal : t -> t -> bool

(** Equality for structured command errors. *)
val error_equal : error -> error -> bool

(** Formats a command error for a person entering a REPL command. *)
val error_to_string : error -> string
