(** Parser for the terminal REPL's command language.

    Accepted commands are [help], [quit], [wallet], [account], [pair], and:

    {v
    order <buy|sell> <market> <quantity> market [reduce-only]
    order <buy|sell> <market> <quantity> limit <price> <gtc|ioc|alo> [reduce-only]
    wallet <0x-address>
    account <0x-address>
    pair <market>
    v}

    Decimal values are exact. Market names are case-sensitive. *)
val parse : string -> (Hl_application.Command.t, Hl_application.Command.error) result
