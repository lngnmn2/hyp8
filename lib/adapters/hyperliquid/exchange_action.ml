module Common = Exchange_action_common

type t = Yojson.Safe.t
type market_catalog = Common.market_catalog

type context = Common.context =
  { network : Network.t
  ; wallet_address : Hl_domain.Wallet.t
  ; vault_address : string option
  ; nonce : int64
  ; market_catalog : market_catalog
  }

type error = Common.error =
  | Unknown_operation of string
  | Invalid_request of string
  | Unknown_market of string

let trading_operations =
  [ "order"
  ; "bulk_orders"
  ; "modify_order"
  ; "bulk_modify_orders_new"
  ; "market_open"
  ; "market_close"
  ]
;;

let cancellation_operations =
  [ "cancel"
  ; "bulk_cancel"
  ; "cancel_by_cloid"
  ; "bulk_cancel_by_cloid"
  ; "schedule_cancel"
  ]
;;

let account_operations =
  [ "update_leverage"; "update_isolated_margin"; "set_referrer"; "create_sub_account" ]
;;

let wallet_operations =
  [ "usd_class_transfer"
  ; "send_asset"
  ; "sub_account_transfer"
  ; "sub_account_spot_transfer"
  ; "vault_usd_transfer"
  ; "usd_transfer"
  ; "spot_transfer"
  ; "withdraw_from_bridge"
  ]
;;

let agent_operations =
  [ "token_delegate"
  ; "approve_agent"
  ; "approve_builder_fee"
  ; "convert_to_multi_sig_user"
  ; "multi_sig"
  ; "agent_enable_dex_abstraction"
  ; "agent_set_abstraction"
  ; "user_dex_abstraction"
  ; "user_set_abstraction"
  ; "noop"
  ]
;;

let of_sdk_call ~context ~name ~request =
  match List.mem name trading_operations with
  | true -> Order_action.of_call ~context ~name ~request
  | false ->
    (match List.mem name cancellation_operations with
     | true -> Cancel_action.of_call ~context ~name ~request
     | false ->
       (match List.mem name account_operations with
        | true -> Account_action.of_call ~context ~name ~request
        | false ->
          (match List.mem name wallet_operations with
           | true -> Wallet_action.of_call ~context ~name ~request
           | false ->
             (match List.mem name agent_operations with
              | true -> Agent_action.of_call ~context ~name ~request
              | false -> Error (Unknown_operation name)))))
;;

let to_json action = action
