#!/usr/bin/env python3
"""Regenerate the checked-in protocol vectors with the official SDK.

This script is test tooling only. It makes no network requests and uses a
well-known throwaway private key, fixed time, and fixed metadata. The runtime
and OCaml libraries do not depend on Python.
"""

from __future__ import annotations

import json
from importlib.metadata import version
from pathlib import Path

import hyperliquid.exchange as exchange_module
from eth_account import Account
from hyperliquid.exchange import Exchange
from hyperliquid.utils.constants import TESTNET_API_URL
from hyperliquid.utils.types import Cloid


SDK_VERSION = "0.24.0"
FIXED_NONCE = 1_700_000_000_000
TEST_PRIVATE_KEY = "0x" + "11" * 32
TEST_ADDRESS = "0x" + "22" * 20
TEST_VAULT = "0x" + "33" * 20
TEST_TOKEN_ID = "0x" + "44" * 20
TEST_CLOID = Cloid.from_str("0x" + "ab" * 16)


def exchange_fixture(vault_address: str | None = None) -> Exchange:
    meta = {
        "universe": [
            {"name": "BTC", "szDecimals": 3},
            {"name": "ETH", "szDecimals": 4},
        ]
    }
    spot_meta = {
        "tokens": [
            {"name": "USDC", "szDecimals": 6, "weiDecimals": 8, "index": 0},
            {"name": "PURR", "szDecimals": 0, "weiDecimals": 8, "index": 1},
        ],
        "universe": [
            {"name": "PURR/USDC", "tokens": [1, 0], "index": 0},
        ],
    }
    exchange = Exchange(
        Account.from_key(TEST_PRIVATE_KEY),
        TESTNET_API_URL,
        vault_address=vault_address,
        meta=meta,
        spot_meta=spot_meta,
    )
    exchange.post = lambda path, payload: {"path": path, "payload": payload}
    def info_post(path, payload):
        query_type = payload["type"]
        if query_type == "clearinghouseState":
            return {
                "assetPositions": [
                    {"position": {"coin": "BTC", "szi": "-0.012"}},
                ]
            }
        if query_type == "spotClearinghouseState":
            return {
                "balances": [
                    {"coin": "PURR", "total": "10", "hold": "2"},
                ]
            }
        if query_type == "allMids":
            return {"BTC": "30000", "ETH": "2000"}
        if query_type == "meta":
            return meta
        if query_type == "spotMeta":
            return spot_meta
        return []

    exchange.info.post = info_post
    return exchange


def plain(value):
    if isinstance(value, Cloid):
        return value.to_raw()
    if isinstance(value, dict):
        return {key: plain(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [plain(item) for item in value]
    return value


def capture(name: str, request: dict[str, object], call) -> dict[str, object]:
    return {"name": name, "request": plain(request), "returned": plain(call())}


def capture_info(name: str, request: dict[str, object], call, info) -> dict[str, object]:
    captured = []

    original_post = info.post

    def record_post(path, payload):
        captured.append({"path": path, "payload": plain(payload)})
        return original_post(path, payload)

    info.post = record_post
    try:
        returned = plain(call())
    finally:
        info.post = original_post
    if len(captured) != 1:
        raise AssertionError(f"{name} should make exactly one /info request")
    return {
        "name": name,
        "request": plain(request),
        "wire": captured[0],
        "returned": returned,
    }


def vectors() -> list[dict[str, object]]:
    exchange_module.get_timestamp_ms = lambda: FIXED_NONCE
    exchange = exchange_fixture()
    cloid = TEST_CLOID
    order_request = {
        "coin": "BTC",
        "is_buy": True,
        "sz": 0.012,
        "limit_px": 30000.5,
        "order_type": {"limit": {"tif": "Gtc"}},
        "reduce_only": True,
    }
    modify_request = {
        "oid": 91490942,
        "order": {
            "coin": "BTC",
            "is_buy": False,
            "sz": 0.006,
            "limit_px": 29900.25,
            "order_type": {"limit": {"tif": "Alo"}},
            "reduce_only": False,
            "cloid": cloid,
        },
    }
    cancel_request = {"coin": "BTC", "oid": 91490942}
    cancel_by_cloid_request = {"coin": "BTC", "cloid": cloid}

    results = [
        capture(
            "order",
            order_request,
            lambda: exchange.order(
                "BTC", True, 0.012, 30000.5, {"limit": {"tif": "Gtc"}}, reduce_only=True
            ),
        ),
        capture(
            "bulk_orders",
            {"orders": [order_request]},
            lambda: exchange.bulk_orders([order_request]),
        ),
        capture(
            "modify_order",
            modify_request,
            lambda: exchange.modify_order(
                91490942,
                "BTC",
                False,
                0.006,
                29900.25,
                {"limit": {"tif": "Alo"}},
                reduce_only=False,
                cloid=cloid,
            ),
        ),
        capture(
            "bulk_modify_orders_new",
            {"modifies": [modify_request]},
            lambda: exchange.bulk_modify_orders_new([modify_request]),
        ),
        capture(
            "market_open",
            {"market": "BTC", "side": "buy", "size": 0.012, "mid": "30000", "slippage": 0.05},
            lambda: exchange.market_open("BTC", True, 0.012, slippage=0.05),
        ),
        capture(
            "market_close",
            {"market": "BTC", "position_size": "-0.012", "mid": "30000", "slippage": 0.05},
            lambda: exchange.market_close("BTC", slippage=0.05),
        ),
        capture("cancel", cancel_request, lambda: exchange.cancel("BTC", 91490942)),
        capture(
            "cancel_by_cloid",
            cancel_by_cloid_request,
            lambda: exchange.cancel_by_cloid("BTC", cloid),
        ),
        capture(
            "bulk_cancel",
            {"cancels": [cancel_request]},
            lambda: exchange.bulk_cancel([cancel_request]),
        ),
        capture(
            "bulk_cancel_by_cloid",
            {"cancels": [cancel_by_cloid_request]},
            lambda: exchange.bulk_cancel_by_cloid([cancel_by_cloid_request]),
        ),
        capture(
            "schedule_cancel",
            {"time": FIXED_NONCE + 6_000},
            lambda: exchange.schedule_cancel(FIXED_NONCE + 6_000),
        ),
        capture(
            "update_leverage",
            {"leverage": 5, "market": "BTC", "is_cross": False},
            lambda: exchange.update_leverage(5, "BTC", is_cross=False),
        ),
        capture(
            "update_isolated_margin",
            {"amount_usd": 10.25, "market": "BTC"},
            lambda: exchange.update_isolated_margin(10.25, "BTC"),
        ),
        capture("set_referrer", {"code": "ABCDEF"}, lambda: exchange.set_referrer("ABCDEF")),
        capture(
            "create_sub_account",
            {"name": "codex-test"},
            lambda: exchange.create_sub_account("codex-test"),
        ),
        capture(
            "usd_class_transfer",
            {"amount": 1.23, "to_perp": True},
            lambda: exchange.usd_class_transfer(1.23, True),
        ),
        capture(
            "send_asset",
            {
                "destination": TEST_ADDRESS,
                "source_dex": "",
                "destination_dex": "spot",
                "token": "PURR:" + TEST_TOKEN_ID,
                "amount": 0.5,
            },
            lambda: exchange.send_asset(
                TEST_ADDRESS, "", "spot", "PURR:" + TEST_TOKEN_ID, 0.5
            ),
        ),
        capture(
            "sub_account_transfer",
            {"sub_account_user": TEST_ADDRESS, "is_deposit": True, "usd": 1_000_000},
            lambda: exchange.sub_account_transfer(TEST_ADDRESS, True, 1_000_000),
        ),
        capture(
            "sub_account_spot_transfer",
            {
                "sub_account_user": TEST_ADDRESS,
                "is_deposit": False,
                "token": "PURR:" + TEST_TOKEN_ID,
                "amount": 0.5,
            },
            lambda: exchange.sub_account_spot_transfer(
                TEST_ADDRESS, False, "PURR:" + TEST_TOKEN_ID, 0.5
            ),
        ),
        capture(
            "vault_usd_transfer",
            {"vault_address": TEST_VAULT, "is_deposit": True, "usd": 1_000_000},
            lambda: exchange.vault_usd_transfer(TEST_VAULT, True, 1_000_000),
        ),
        capture(
            "usd_transfer",
            {"amount": 1.23, "destination": TEST_ADDRESS},
            lambda: exchange.usd_transfer(1.23, TEST_ADDRESS),
        ),
        capture(
            "spot_transfer",
            {"amount": 0.5, "destination": TEST_ADDRESS, "token": "PURR:" + TEST_TOKEN_ID},
            lambda: exchange.spot_transfer(0.5, TEST_ADDRESS, "PURR:" + TEST_TOKEN_ID),
        ),
        capture(
            "token_delegate",
            {"validator": TEST_ADDRESS, "wei": 10**18, "is_undelegate": False},
            lambda: exchange.token_delegate(TEST_ADDRESS, 10**18, False),
        ),
        capture(
            "withdraw_from_bridge",
            {"amount": 1.23, "destination": TEST_ADDRESS},
            lambda: exchange.withdraw_from_bridge(1.23, TEST_ADDRESS),
        ),
        capture(
            "approve_agent",
            {
                "name": "codex-test",
                "generated_agent_key": "0x" + "55" * 32,
                "generated_agent_address": Account.from_key("0x" + "55" * 32).address,
            },
            lambda: exchange.approve_agent("codex-test"),
        ),
        capture(
            "approve_builder_fee",
            {"builder": TEST_ADDRESS, "max_fee_rate": "0.001%"},
            lambda: exchange.approve_builder_fee(TEST_ADDRESS, "0.001%"),
        ),
        capture(
            "convert_to_multi_sig_user",
            {"authorized_users": [TEST_ADDRESS, TEST_VAULT], "threshold": 2},
            lambda: exchange.convert_to_multi_sig_user([TEST_ADDRESS, TEST_VAULT], 2),
        ),
        capture(
            "multi_sig",
            {
                "multi_sig_user": TEST_ADDRESS,
                "inner_action": {"type": "noop"},
                "signatures": [
                    {"r": "0x" + "66" * 32, "s": "0x" + "77" * 32, "v": 27}
                ],
                "nonce": FIXED_NONCE,
                "vault_address": TEST_VAULT,
            },
            lambda: exchange.multi_sig(
                TEST_ADDRESS,
                {"type": "noop"},
                [{"r": "0x" + "66" * 32, "s": "0x" + "77" * 32, "v": 27}],
                FIXED_NONCE,
                vault_address=TEST_VAULT,
            ),
        ),
        capture("agent_enable_dex_abstraction", {}, exchange.agent_enable_dex_abstraction),
        capture(
            "agent_set_abstraction",
            {"abstraction": "u"},
            lambda: exchange.agent_set_abstraction("u"),
        ),
        capture(
            "user_dex_abstraction",
            {"user": TEST_ADDRESS, "enabled": True},
            lambda: exchange.user_dex_abstraction(TEST_ADDRESS, True),
        ),
        capture(
            "user_set_abstraction",
            {"user": TEST_ADDRESS, "abstraction": "unifiedAccount"},
            lambda: exchange.user_set_abstraction(TEST_ADDRESS, "unifiedAccount"),
        ),
        capture("noop", {"nonce": FIXED_NONCE}, lambda: exchange.noop(FIXED_NONCE)),
    ]

    info = exchange.info
    info_vectors = [
        capture_info("info_user_state", {"user": TEST_ADDRESS, "dex": ""}, lambda: info.user_state(TEST_ADDRESS), info),
        capture_info("info_spot_user_state", {"user": TEST_ADDRESS}, lambda: info.spot_user_state(TEST_ADDRESS), info),
        capture_info("info_open_orders", {"user": TEST_ADDRESS, "dex": ""}, lambda: info.open_orders(TEST_ADDRESS), info),
        capture_info("info_frontend_open_orders", {"user": TEST_ADDRESS, "dex": ""}, lambda: info.frontend_open_orders(TEST_ADDRESS), info),
        capture_info("info_all_mids", {"dex": ""}, lambda: info.all_mids(), info),
        capture_info("info_user_fills", {"user": TEST_ADDRESS}, lambda: info.user_fills(TEST_ADDRESS), info),
        capture_info("info_user_fills_by_time", {"user": TEST_ADDRESS, "start_time": FIXED_NONCE - 60_000}, lambda: info.user_fills_by_time(TEST_ADDRESS, FIXED_NONCE - 60_000), info),
        capture_info("info_meta", {}, info.meta, info),
        capture_info("info_spot_meta", {}, info.spot_meta, info),
    ]
    results.extend(info_vectors)
    return results


def commands() -> list[dict[str, object]]:
    exchange = exchange_fixture()
    info = exchange.info

    wallet_call = capture_info(
        "wallet_spot_state",
        {"user": TEST_ADDRESS},
        lambda: info.spot_user_state(TEST_ADDRESS),
        info,
    )
    wallet_state = wallet_call["returned"]
    wallet_balances = [
        {"token": balance["coin"], "total": balance["total"], "hold": balance["hold"]}
        for balance in wallet_state["balances"]
    ]

    account_call = capture_info(
        "account_perpetual_state",
        {"user": TEST_ADDRESS, "dex": ""},
        lambda: info.user_state(TEST_ADDRESS),
        info,
    )
    account_state = account_call["returned"]
    positions = [
        {
            "market": item["position"]["coin"],
            "size": item["position"]["szi"],
            "entry_price": item["position"].get("entryPx"),
        }
        for item in account_state["assetPositions"]
    ]

    pair_meta_call = capture_info(
        "pair_metadata", {"dex": ""}, info.meta, info
    )
    pair_mids_call = capture_info(
        "pair_mids", {"dex": ""}, info.all_mids, info
    )
    pair_name = "BTC"
    pair_metadata = next(
        item for item in pair_meta_call["returned"]["universe"]
        if item["name"] == pair_name
    )
    pair_mid = pair_mids_call["returned"][pair_name]

    return [
        {
            "name": "wallet",
            "request": {"address": TEST_ADDRESS},
            "calls": [wallet_call],
            "returned": {
                "address": TEST_ADDRESS,
                "balances": wallet_balances,
            },
        },
        {
            "name": "account",
            "request": {"address": TEST_ADDRESS},
            "calls": [account_call],
            "returned": {
                "address": TEST_ADDRESS,
                "positions": positions,
            },
        },
        {
            "name": "pair",
            "request": {"market": pair_name},
            "calls": [pair_meta_call, pair_mids_call],
            "returned": {
                "market": pair_name,
                "mid": pair_mid,
                "size_decimals": pair_metadata["szDecimals"],
            },
        },
    ]


def vault_vectors() -> list[dict[str, object]]:
    exchange = exchange_fixture(vault_address=TEST_VAULT)
    order_request = {
        "coin": "BTC",
        "is_buy": True,
        "sz": 0.012,
        "limit_px": 30000.5,
        "order_type": {"limit": {"tif": "Gtc"}},
        "reduce_only": True,
    }
    multi_sig_request = {
        "multi_sig_user": TEST_ADDRESS,
        "inner_action": {"type": "noop"},
        "signatures": [
            {"r": "0x" + "66" * 32, "s": "0x" + "77" * 32, "v": 27}
        ],
        "nonce": FIXED_NONCE,
        "vault_address": TEST_TOKEN_ID,
    }
    cases = [
        (
            "order",
            order_request,
            lambda: exchange.order(
                "BTC", True, 0.012, 30000.5, {"limit": {"tif": "Gtc"}}, reduce_only=True
            ),
        ),
        ("set_referrer", {"code": "HYP8"}, lambda: exchange.set_referrer("HYP8")),
        (
            "create_sub_account",
            {"name": "Research"},
            lambda: exchange.create_sub_account("Research"),
        ),
        (
            "usd_class_transfer",
            {"amount": 1.25, "to_perp": True},
            lambda: exchange.usd_class_transfer(1.25, True),
        ),
        (
            "send_asset",
            {
                "destination": TEST_ADDRESS,
                "source_dex": "",
                "destination_dex": "spot",
                "token": "PURR",
                "amount": 1.25,
            },
            lambda: exchange.send_asset(TEST_ADDRESS, "", "spot", "PURR", 1.25),
        ),
        (
            "sub_account_transfer",
            {"sub_account_user": TEST_ADDRESS, "is_deposit": True, "usd": 50},
            lambda: exchange.sub_account_transfer(TEST_ADDRESS, True, 50),
        ),
        (
            "sub_account_spot_transfer",
            {
                "sub_account_user": TEST_ADDRESS,
                "is_deposit": True,
                "token": "PURR",
                "amount": 2.5,
            },
            lambda: exchange.sub_account_spot_transfer(TEST_ADDRESS, True, "PURR", 2.5),
        ),
        (
            "vault_usd_transfer",
            {"vault_address": TEST_ADDRESS, "is_deposit": True, "usd": 50},
            lambda: exchange.vault_usd_transfer(TEST_ADDRESS, True, 50),
        ),
        (
            "multi_sig",
            multi_sig_request,
            lambda: exchange.multi_sig(
                TEST_ADDRESS,
                {"type": "noop"},
                multi_sig_request["signatures"],
                FIXED_NONCE,
                vault_address=TEST_TOKEN_ID,
            ),
        ),
        ("noop", {"nonce": FIXED_NONCE}, lambda: exchange.noop(FIXED_NONCE)),
    ]
    vectors = []
    for operation, request, call in cases:
        vector = capture("vault_" + operation, request, call)
        vector["operation"] = operation
        vector["vault_address"] = TEST_VAULT
        vectors.append(vector)
    return vectors


def main() -> None:
    installed = version("hyperliquid-python-sdk")
    if installed != SDK_VERSION:
        raise SystemExit(
            f"Expected official SDK {SDK_VERSION}, found {installed}; "
            "update this pin and review every fixture diff before regenerating."
        )

    original_timestamp = exchange_module.get_timestamp_ms
    original_token_hex = exchange_module.secrets.token_hex
    exchange_module.secrets.token_hex = lambda size: "55" * size
    try:
        document = {
            "sdk": "hyperliquid-dex/hyperliquid-python-sdk",
            "version": SDK_VERSION,
            "fixed_nonce": FIXED_NONCE,
            "wallet_address": Account.from_key(TEST_PRIVATE_KEY).address,
            "vectors": vectors(),
            "vault_vectors": vault_vectors(),
            "commands": commands(),
        }
    finally:
        exchange_module.get_timestamp_ms = original_timestamp
        exchange_module.secrets.token_hex = original_token_hex

    destination = Path(__file__).parents[1] / "fixtures" / "python_sdk_0_24_0.json"
    destination.parent.mkdir(parents=True, exist_ok=True)
    destination.write_text(json.dumps(document, indent=2, sort_keys=True) + "\n")
    print(
        f"Wrote {len(document['vectors'])} SDK vectors and "
        f"{len(document['vault_vectors'])} configured-vault vectors, and "
        f"{len(document['commands'])} command vectors to {destination}"
    )


if __name__ == "__main__":
    main()
