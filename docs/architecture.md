# Architecture and development method

## Dependency direction

```mermaid
flowchart LR
  Terminal[Terminal input and output] --> Application[Application commands and REPL]
  Application --> Domain[Pure domain values]
  Application --> Ports[Order and read-query capabilities]
  Paper[Paper adapter] --> Ports
  Paper --> Domain
  Hyperliquid[Hyperliquid adapter] --> Ports
  Hyperliquid --> Domain
  Hyperliquid --> Effects[Injected HTTP, signer, clock, GPG, catalog, and quote capabilities]
```

`Hl_domain` has no dependency on terminal, JSON, network, or signing code.
`Hl_application` interprets commands through the order-submission and read-query
ports. The terminal adapter parses strings and renders replies. The paper
adapter previews orders and reports read queries unavailable.

The Hyperliquid adapter contains the wire codecs and the `Live_exchange` and
`Live_read_queries` functors. `Live_order_submission` translates a validated
domain order into an SDK-compatible action. The functors require transport,
signer, clock, metadata, and quote modules. The concrete local signer is
activated only after `Key_store` decrypts a GPG record, rederives and compares
the complete public identity, and passes a sign/recover test. The REPL startup
check runs before command input. Use `Live_exchange.execute_sdk_call` for
wallet actions whose timestamp appears in both the action and outer request;
one clock value is shared with the signer.

## Abstraction barriers

Meaningful domain types have `.mli` interfaces. Constructors establish the
invariants, while observers expose only domain facts. JSON exists at the
protocol boundary and is hidden behind the action/query interfaces. `Http.S`,
`Signer.S`, `Clock.S`, and `Gpg.S` describe required effects as module
capabilities, so pure action hashing, EIP-712 encoding, and key derivation can
be checked independently from HTTP, terminal, and process I/O.

## TDD and XP loop

1. Record an operation's exact input, SDK return value, and relevant wire body
   from the pinned official Python SDK.
2. Write a test against the public OCaml interface using that vector.
3. Implement the smallest domain or adapter function that passes it.
4. Refactor names, signatures, and modules while preserving the vector tests.

The fixture generator is offline: it uses a fixed throwaway test key, fixed
time and metadata, and mocked HTTP posts. Tests never submit exchange orders.
The SDK compatibility contract is in
[`sdk-compatibility.md`](sdk-compatibility.md).
