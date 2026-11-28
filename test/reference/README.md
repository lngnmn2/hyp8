# Official SDK reference vectors

Install the pinned official SDK in the Python environment used for fixture
generation:

```sh
python3 -m pip install -r test/reference/requirements.txt
python3 test/reference/generate_sdk_vectors.py
```

The generator rejects any SDK version other than 0.24.0. It captures every
supported trading, wallet, and account exchange method, each supported info
query, ten configured-vault signing cases, and the `wallet`, `account`, and
`pair` command compositions. Review fixture changes as protocol changes. The
generator fixes the wallet key, nonce, market metadata, and response transport;
it does not contact mainnet or testnet.

Python is used only to create the checked-in oracle fixture. The application,
domain, and runtime are OCaml.
