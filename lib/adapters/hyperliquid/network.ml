type t =
  | Mainnet
  | Testnet

let api_url = function
  | Mainnet -> "https://api.hyperliquid.xyz"
  | Testnet -> "https://api.hyperliquid-testnet.xyz"
;;

let chain_name = function
  | Mainnet -> "Mainnet"
  | Testnet -> "Testnet"
;;

let signature_chain_id = function
  | Mainnet | Testnet -> "0x66eee"
;;
