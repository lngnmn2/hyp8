# Hyperliquid Trading Assistant

A small terminal REPL with an exact-decimal domain model and a pure OCaml core.
The initial commands are:

```text
help
wallet <0x-address>
account <0x-address>
pair <market>
order <buy|sell> <market> <quantity> market [reduce-only]
order <buy|sell> <market> <quantity> limit <price> <gtc|ioc|alo> [reduce-only]
quit
```

The checked-in executable runs in paper mode. It previews orders and reports
that live reads are not configured. The Hyperliquid adapter includes an
injected live signer interface and a GPG-backed local signer. The executable
decrypts and validates the key before it accepts REPL commands; order
submission remains in paper mode until a live HTTP and market-data adapter is
configured.

## Build and run

With the project's OCaml switch active:

```sh
opam exec -- dune build
opam exec -- dune exec bin/main.exe
opam exec -- dune build @runtest
```

### GPG key setup

The default encrypted key file is `key.txt.gpg`, which is ignored by Git.
Create it with:

```sh
opam exec -- dune exec bin/main.exe -- --store-key
```

Enter the expected account address and the complete uncompressed public key
(`0x04` plus 64 coordinate bytes). Then enter the 32-byte private key at the
hidden prompt. The program derives the address and public key, compares both
against the expected values, and runs a sign/recover self-test before asking
GPG to write anything. GPG prompts for the encryption passphrase through its
configured pinentry and encrypts with AES-256. The encrypted file is written
atomically with owner-only permissions.

At startup, the REPL decrypts the key file through `gpg`, validates its record,
derives the public identity again, compares it with the encrypted metadata,
and runs another sign/recover self-test. It reads no commands unless every
check passes. The identity is compared in full: all 65 bytes of the
uncompressed public key and all 20 bytes of the address.

```sh
opam exec -- dune exec bin/main.exe
```

Use `--store-key path` and `--key-file path` for a different encrypted file.
GPG and the system `libsecp256k1` shared library must be available at runtime.

The official Python SDK is used only by the reference-vector generator in
[`test/reference`](test/reference/README.md). Runtime protocol code is OCaml;
the signer uses the native `libsecp256k1` primitive and GPG handles encrypted
storage.

## Design notes

- [Domain model and vocabulary](docs/domain-model.md)
- [Module boundaries and effects](docs/architecture.md)
- [SDK compatibility vectors](docs/sdk-compatibility.md)
