type t =
  | Help
  | Quit
  | Place_order of Hl_domain.Order.t
  | Show_wallet of Hl_domain.Wallet.t
  | Show_account of Hl_domain.Wallet.t
  | Show_pair of Hl_domain.Market.t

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

let equal left right =
  match left, right with
  | Help, Help | Quit, Quit -> true
  | Place_order left, Place_order right -> Hl_domain.Order.equal left right
  | Show_wallet left, Show_wallet right | Show_account left, Show_account right ->
    Hl_domain.Wallet.equal left right
  | Show_pair left, Show_pair right -> Hl_domain.Market.equal left right
  | Help, (Quit | Place_order _ | Show_wallet _ | Show_account _ | Show_pair _)
  | Quit, (Help | Place_order _ | Show_wallet _ | Show_account _ | Show_pair _)
  | Place_order _, (Help | Quit | Show_wallet _ | Show_account _ | Show_pair _)
  | Show_wallet _, (Help | Quit | Place_order _ | Show_account _ | Show_pair _)
  | Show_account _, (Help | Quit | Place_order _ | Show_wallet _ | Show_pair _)
  | Show_pair _, (Help | Quit | Place_order _ | Show_wallet _ | Show_account _) -> false
;;

let error_equal left right =
  match left, right with
  | Empty_input, Empty_input | Invalid_syntax, Invalid_syntax -> true
  | Unknown_command left, Unknown_command right -> String.equal left right
  | Invalid_side Hl_domain.Side.Invalid_word, Invalid_side Hl_domain.Side.Invalid_word
  | ( Invalid_time_in_force Hl_domain.Time_in_force.Invalid_word
    , Invalid_time_in_force Hl_domain.Time_in_force.Invalid_word ) -> true
  | Invalid_market Hl_domain.Market.Empty, Invalid_market Hl_domain.Market.Empty
  | ( Invalid_market Hl_domain.Market.Contains_whitespace
    , Invalid_market Hl_domain.Market.Contains_whitespace ) -> true
  | ( Invalid_quantity Hl_domain.Quantity.Not_positive
    , Invalid_quantity Hl_domain.Quantity.Not_positive )
  | Invalid_price Hl_domain.Price.Not_positive, Invalid_price Hl_domain.Price.Not_positive
    -> true
  | ( Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Empty)
    , Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Empty) )
  | ( Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Invalid_syntax)
    , Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Invalid_syntax)
    )
  | ( Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Empty)
    , Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Empty) )
  | ( Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Invalid_syntax)
    , Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Invalid_syntax) ) ->
    true
  | ( Invalid_wallet Hl_domain.Wallet.Invalid_length
    , Invalid_wallet Hl_domain.Wallet.Invalid_length )
  | ( Invalid_wallet Hl_domain.Wallet.Invalid_prefix
    , Invalid_wallet Hl_domain.Wallet.Invalid_prefix )
  | ( Invalid_wallet Hl_domain.Wallet.Invalid_hex
    , Invalid_wallet Hl_domain.Wallet.Invalid_hex ) -> true
  | _ -> false
;;

let error_to_string = function
  | Empty_input -> "Enter help, a wallet/account/pair query, or an order command."
  | Unknown_command command -> "Unknown command: " ^ command
  | Invalid_wallet Hl_domain.Wallet.Invalid_length ->
    "Wallet address must contain 20 hexadecimal bytes."
  | Invalid_wallet Hl_domain.Wallet.Invalid_prefix -> "Wallet address must start with 0x."
  | Invalid_wallet Hl_domain.Wallet.Invalid_hex ->
    "Wallet address must contain only hexadecimal digits."
  | Invalid_syntax ->
    "Use wallet <0x-address>, account <0x-address>, pair <market>, or: "
    ^ "order <buy|sell> <market> <quantity> market [reduce-only], or "
    ^ "order <buy|sell> <market> <quantity> limit <price> <gtc|ioc|alo> "
    ^ "[reduce-only]."
  | Invalid_side Hl_domain.Side.Invalid_word -> "Side must be buy or sell."
  | Invalid_market Hl_domain.Market.Empty -> "Market name cannot be empty."
  | Invalid_market Hl_domain.Market.Contains_whitespace ->
    "Market name cannot contain whitespace."
  | Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Empty) ->
    "Quantity is required."
  | Invalid_quantity (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Invalid_syntax)
    -> "Quantity must be a plain decimal number."
  | Invalid_quantity Hl_domain.Quantity.Not_positive ->
    "Quantity must be greater than zero."
  | Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Empty) ->
    "Limit price is required."
  | Invalid_price (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Invalid_syntax) ->
    "Limit price must be a plain decimal number."
  | Invalid_price Hl_domain.Price.Not_positive -> "Limit price must be greater than zero."
  | Invalid_time_in_force Hl_domain.Time_in_force.Invalid_word ->
    "Time in force must be gtc, ioc, or alo."
;;
