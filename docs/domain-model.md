# Domain model

## Bounded contexts and vocabulary

The assistant uses three small contexts with explicit boundaries:

- **Trading** names a perpetual market, a side, a positive quantity, an order
  kind, and a position effect. A limit order also names a positive price and a
  time in force. A market order is an immediate execution request; the
  Hyperliquid adapter encodes it as an IOC limit order using the current mid.
- **Wallet and account** distinguish a wallet address and spot balances from a
  perpetual account's signed open positions. A position size is signed: its
  sign carries long/short direction. A reduce-only order constrains exposure
  changes at the exchange.
- **Pair data** treats the market name, current mid price, and size precision as
  a single quote read from metadata and mids.

The REPL command algebra is `Place_order`, `Show_wallet`, `Show_account`, and
`Show_pair`, plus help and quit. Commands contain domain values after parsing;
terminal strings do not leak into the application model.

## Invariants

- Decimal, price, and quantity values are parsed without binary floating point.
- Prices and quantities are positive; signed position sizes use `Decimal`.
- Wallet addresses have a `0x` prefix and exactly 20 hexadecimal bytes. They
  are stored in lowercase for stable equality and display.
- Market names are case-sensitive, nonempty, and contain no whitespace.
- SDK metadata determines whether a market is listed and its size precision.
- Account and wallet summaries are immutable values. API JSON is decoded at
  the adapter edge before the values enter the application.

## Domain events and outcomes

An order command is a request to submit. `Previewed` records a paper-mode
interpretation; `Submitted` means the exchange accepted the submission request,
not that it filled. Transport, signing, market-data, exchange-rejection, and
response-shape failures remain distinct values at the port boundary.

No balance, position, or fill is inferred from an order submission response.
Those facts come from read queries and are modeled separately.
