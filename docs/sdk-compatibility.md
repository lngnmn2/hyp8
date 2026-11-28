# Hyperliquid SDK compatibility contract

The official Python SDK is the protocol oracle for this project. The reference
version is `hyperliquid-python-sdk==0.24.0`. Its values are captured by
[`test/reference/generate_sdk_vectors.py`](../test/reference/generate_sdk_vectors.py)
and checked in at
[`test/fixtures/python_sdk_0_24_0.json`](../test/fixtures/python_sdk_0_24_0.json).
The API wire formats are documented by Hyperliquid's
[exchange endpoint](https://hyperliquid.gitbook.io/Hyperliquid-docs/for-developers/api/exchange-endpoint)
and [info endpoint](https://hyperliquid.gitbook.io/Hyperliquid-docs/for-developers/api/info-endpoint);
the SDK package is maintained in the
[official Python SDK repository](https://github.com/hyperliquid-dex/hyperliquid-python-sdk).

The generator uses the SDK itself, a fixed test private key, a fixed millisecond
nonce, fixed market metadata, and a mocked `POST`. It makes no exchange request.
The signature values are produced by the SDK's real signing functions. The test
key is public fixture data and has no funds. OCaml tests compare action and info
request encoding with these fixtures, and sign each exchange vector with the
local implementation to compare `r`, `s`, and `v` against the SDK signature.

The fixture contains 42 method vectors: 33 `/exchange` actions and 9 `/info`
queries. Ten additional SDK vectors run with an outer vault configured and cover
the actions whose signing-vault and request-vault behavior differs. Three
command vectors exercise the higher-level `wallet`, `account`, and `pair` reads,
including their decoded domain summaries.

The compatibility surface is the SDK's trading, wallet, and account API:

- Orders: `order`, `bulk_orders`, `modify_order`, `bulk_modify_orders_new`,
  `market_open`, `market_close`, `cancel`, `cancel_by_cloid`, `bulk_cancel`,
  `bulk_cancel_by_cloid`, and `schedule_cancel`.
- Account: `update_leverage`, `update_isolated_margin`, `set_referrer`, and
  `create_sub_account`.
- Wallet: `usd_class_transfer`, `send_asset`, `sub_account_transfer`,
  `sub_account_spot_transfer`, `vault_usd_transfer`, `usd_transfer`,
  `spot_transfer`, `token_delegate`, `withdraw_from_bridge`, `approve_agent`,
  `approve_builder_fee`,
  `convert_to_multi_sig_user`, `multi_sig`, `agent_enable_dex_abstraction`,
  `agent_set_abstraction`, `user_dex_abstraction`, `user_set_abstraction`, and
  `noop`.
- Pair/account reads: user state, spot user state, open orders, frontend open
  orders, all mids, user fills, fills by time, perpetual metadata, and spot
  metadata.

Spot/perpetual deployment, validator, and protocol-governance methods are
outside this trading assistant's supported surface. Adding one requires a new
SDK-generated vector and a parity test before its OCaml implementation.

Market opens/closes are high-level SDK operations. The SDK turns them into an
IOC limit order using a mid price, slippage, and asset precision. Their vectors
protect the fixed-input high-level calculation and resulting order action.

The fixture is not a claim that a signed request will be accepted by a live
exchange. It establishes wire, digest, signature, and returned-envelope parity
for the captured inputs. It does not establish parity for arbitrary values or
exchange acceptance; market availability and account state remain separate
runtime outcomes.
