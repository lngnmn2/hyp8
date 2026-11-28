let decimal text =
  match Hl_domain.Decimal.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("expected decimal: " ^ text)
;;

let rounded_decimal = function
  | Ok value -> value
  | Error Hl_domain.Decimal.Invalid_precision ->
    Alcotest.fail "valid rounding precision was rejected"
;;

let price text =
  match Hl_domain.Price.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("expected price: " ^ text)
;;

let quantity text =
  match Hl_domain.Quantity.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("expected quantity: " ^ text)
;;

let market text =
  match Hl_domain.Market.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("expected market: " ^ text)
;;

module Ready_preflight = struct
  let run ~report:_ = Ok ()
end

let test_decimal_examples () =
  Alcotest.(check string)
    "canonical decimal"
    "12.34"
    (Hl_domain.Decimal.to_string (decimal "+0012.3400"));
  Alcotest.(check string)
    "small exact decimal"
    "0.00000001"
    (Hl_domain.Decimal.to_string (decimal "0.0000000100"));
  Alcotest.(check int)
    "decimal comparison"
    1
    (Hl_domain.Decimal.compare (decimal "0.1") (decimal "0.09"));
  Alcotest.(check string)
    "negative decimal"
    "-3.25"
    (Hl_domain.Decimal.to_string (decimal "-03.250"));
  Alcotest.(check string)
    "exact decimal multiplication"
    "31500"
    (Hl_domain.Decimal.to_string
       (Hl_domain.Decimal.multiply (decimal "30000") (decimal "1.05")));
  Alcotest.(check string)
    "significant ties-to-even"
    "1.2346"
    (Hl_domain.Decimal.to_string
       (rounded_decimal
          (Hl_domain.Decimal.round_significant ~digits:5 (decimal "1.23456"))));
  Alcotest.(check string)
    "fractional ties-to-even"
    "1.22"
    (Hl_domain.Decimal.to_string
       (rounded_decimal (Hl_domain.Decimal.round_places ~places:2 (decimal "1.225"))));
  Alcotest.(check bool)
    "invalid rounding precision is explicit"
    true
    (match Hl_domain.Decimal.round_significant ~digits:0 (decimal "1.2") with
     | Error Hl_domain.Decimal.Invalid_precision -> true
     | Ok _ -> false)
;;

let test_decimal_rejections () =
  List.iter
    (fun text ->
       match Hl_domain.Decimal.of_string text with
       | Error _ -> ()
       | Ok _ -> Alcotest.fail ("unexpected decimal acceptance: " ^ text))
    [ ""; "1."; ".5"; "1.2.3"; " 1"; "1e3" ]
;;

let decimal_round_trip =
  QCheck.Test.make
    ~count:500
    ~name:"decimal rendering round trips"
    QCheck.string
    (fun text ->
       match Hl_domain.Decimal.of_string text with
       | Error _ -> true
       | Ok value ->
         (match Hl_domain.Decimal.of_string (Hl_domain.Decimal.to_string value) with
          | Error _ -> false
          | Ok reparsed -> Hl_domain.Decimal.equal value reparsed))
;;

let test_positive_financial_values () =
  Alcotest.(check string)
    "price spelling"
    "90000.25"
    (Hl_domain.Price.to_string (price "090000.250"));
  Alcotest.(check string)
    "quantity spelling"
    "0.0125"
    (Hl_domain.Quantity.to_string (quantity "0.012500"));
  List.iter
    (fun text ->
       match Hl_domain.Price.of_string text with
       | Error Hl_domain.Price.Not_positive -> ()
       | Error (Hl_domain.Price.Decimal_error _) ->
         Alcotest.fail ("unexpected price parse error: " ^ text)
       | Ok _ -> Alcotest.fail ("unexpected non-positive price: " ^ text))
    [ "0"; "-1" ];
  List.iter
    (fun text ->
       match Hl_domain.Quantity.of_string text with
       | Error Hl_domain.Quantity.Not_positive -> ()
       | Error (Hl_domain.Quantity.Decimal_error _) ->
         Alcotest.fail ("unexpected quantity parse error: " ^ text)
       | Ok _ -> Alcotest.fail ("unexpected non-positive quantity: " ^ text))
    [ "0"; "-0.1" ]
;;

let test_market_and_enum_values () =
  Alcotest.(check string)
    "market spelling"
    "xyz:TSLA"
    (Hl_domain.Market.to_string (market "xyz:TSLA"));
  List.iter
    (fun text ->
       match Hl_domain.Market.of_string text with
       | Error _ -> ()
       | Ok _ -> Alcotest.fail ("unexpected market acceptance: " ^ text))
    [ ""; "BTC USD" ];
  Alcotest.(check bool)
    "buy parser"
    (match Hl_domain.Side.of_string "buy" with
     | Ok Hl_domain.Side.Buy -> true
     | Ok Hl_domain.Side.Sell | Error _ -> false)
    true;
  Alcotest.(check bool)
    "ALO parser"
    (match Hl_domain.Time_in_force.of_string "alo" with
     | Ok Hl_domain.Time_in_force.Alo -> true
     | Ok (Hl_domain.Time_in_force.Gtc | Hl_domain.Time_in_force.Ioc) | Error _ -> false)
    true
;;

let test_wallet_and_summary_invariants () =
  let address text =
    match Hl_domain.Wallet.of_string text with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "expected a valid wallet"
  in
  let wallet = address "0x2222222222222222222222222222222222222222" in
  Alcotest.(check string)
    "wallet address is canonical lowercase"
    "0x2222222222222222222222222222222222222222"
    (Hl_domain.Wallet.to_string wallet);
  (match
     Hl_domain.Wallet_summary.balance
       ~token:"USDC"
       ~total:(decimal "10")
       ~hold:(decimal "2")
   with
   | Ok _ -> ()
   | Error _ -> Alcotest.fail "valid spot balance was rejected");
  (match
     Hl_domain.Wallet_summary.balance ~token:"" ~total:(decimal "10") ~hold:(decimal "2")
   with
   | Error Hl_domain.Wallet_summary.Empty_token -> ()
   | Error _ -> Alcotest.fail "wrong empty-token error"
   | Ok _ -> Alcotest.fail "empty token was accepted");
  match
    Hl_domain.Wallet_summary.balance
      ~token:"USDC"
      ~total:(decimal "1")
      ~hold:(decimal "2")
  with
  | Error Hl_domain.Wallet_summary.Hold_exceeds_total -> ()
  | Error _ -> Alcotest.fail "wrong held-balance error"
  | Ok _ -> Alcotest.fail "held balance above total was accepted"
;;

let test_order_observers () =
  let order =
    Hl_domain.Order.create
      ~market:(market "BTC")
      ~side:Hl_domain.Side.Buy
      ~quantity:(quantity "0.01")
      ~kind:
        (Hl_domain.Order_kind.Limit
           { price = price "90000"; time_in_force = Hl_domain.Time_in_force.Gtc })
      ~position_effect:Hl_domain.Position_effect.Reduce_only
  in
  Alcotest.(check string)
    "market observer"
    "BTC"
    (Hl_domain.Market.to_string (Hl_domain.Order.market order));
  Alcotest.(check string)
    "order display"
    "buy 0.01 BTC limit 90000 gtc reduce-only"
    (Format.asprintf "%a" Hl_domain.Order.pp order);
  Alcotest.(check bool)
    "order equality"
    true
    (Hl_domain.Order.equal
       order
       (Hl_domain.Order.create
          ~market:(market "BTC")
          ~side:Hl_domain.Side.Buy
          ~quantity:(quantity "0.0100")
          ~kind:
            (Hl_domain.Order_kind.Limit
               { price = price "90000.00"; time_in_force = Hl_domain.Time_in_force.Gtc })
          ~position_effect:Hl_domain.Position_effect.Reduce_only))
;;

let test_terminal_command_parser () =
  let expected =
    Hl_application.Command.Place_order
      (Hl_domain.Order.create
         ~market:(market "BTC")
         ~side:Hl_domain.Side.Buy
         ~quantity:(quantity "0.01")
         ~kind:
           (Hl_domain.Order_kind.Limit
              { price = price "90000"; time_in_force = Hl_domain.Time_in_force.Gtc })
         ~position_effect:Hl_domain.Position_effect.May_open_or_close)
  in
  (match Hl_terminal.Command.parse "order buy BTC 0.01 limit 90000 gtc" with
   | Ok command ->
     Alcotest.(check bool)
       "parsed command"
       true
       (Hl_application.Command.equal expected command)
   | Error error -> Alcotest.fail (Hl_application.Command.error_to_string error));
  (match Hl_terminal.Command.parse "order sell xyz:TSLA 2 market reduce-only" with
   | Ok (Hl_application.Command.Place_order order) ->
     Alcotest.(check bool)
       "reduce-only is retained"
       true
       (Hl_domain.Position_effect.equal
          (Hl_domain.Order.position_effect order)
          Hl_domain.Position_effect.Reduce_only)
   | Ok
       ( Hl_application.Command.Help
       | Hl_application.Command.Quit
       | Hl_application.Command.Show_wallet _
       | Hl_application.Command.Show_account _
       | Hl_application.Command.Show_pair _ ) -> Alcotest.fail "expected order command"
   | Error error -> Alcotest.fail (Hl_application.Command.error_to_string error));
  List.iter
    (fun line ->
       match Hl_terminal.Command.parse line with
       | Error _ -> ()
       | Ok _ -> Alcotest.fail ("unexpected command acceptance: " ^ line))
    [ ""
    ; "order buy BTC 0 limit 1 gtc"
    ; "order buy BTC 1 limit 0 gtc"
    ; "order buy BTC 1 limit 10 maybe"
    ]
;;

let test_wallet_account_pair_command_parser () =
  let address = "0x2222222222222222222222222222222222222222" in
  let wallet =
    match Hl_domain.Wallet.of_string address with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture wallet address should be valid"
  in
  List.iter
    (fun (line, expected) ->
       match Hl_terminal.Command.parse line with
       | Ok command ->
         Alcotest.(check bool)
           ("parsed " ^ line)
           true
           (Hl_application.Command.equal expected command)
       | Error error -> Alcotest.fail (Hl_application.Command.error_to_string error))
    [ "wallet " ^ address, Hl_application.Command.Show_wallet wallet
    ; "account " ^ address, Hl_application.Command.Show_account wallet
    ; "pair BTC", Hl_application.Command.Show_pair (market "BTC")
    ];
  match Hl_terminal.Command.parse "wallet 0x123" with
  | Error (Hl_application.Command.Invalid_wallet Hl_domain.Wallet.Invalid_length) -> ()
  | Error error ->
    Alcotest.fail
      ("wrong wallet parse error: " ^ Hl_application.Command.error_to_string error)
  | Ok _ -> Alcotest.fail "invalid wallet address was accepted"
;;

let test_paper_submission () =
  let module Submission = Hl_paper.Order_submission in
  let order =
    Hl_domain.Order.create
      ~market:(market "ETH")
      ~side:Hl_domain.Side.Sell
      ~quantity:(quantity "0.5")
      ~kind:Hl_domain.Order_kind.Market
      ~position_effect:Hl_domain.Position_effect.May_open_or_close
  in
  match Submission.submit order with
  | Ok Hl_ports.Order_submission.Previewed -> ()
  | Ok Hl_ports.Order_submission.Submitted ->
    Alcotest.fail "paper adapter must not report a live submission"
  | Error _ -> Alcotest.fail "paper preview should not fail"
;;

let test_repl_interprets_commands () =
  let order =
    Hl_domain.Order.create
      ~market:(market "BTC")
      ~side:Hl_domain.Side.Buy
      ~quantity:(quantity "0.01")
      ~kind:Hl_domain.Order_kind.Market
      ~position_effect:Hl_domain.Position_effect.May_open_or_close
  in
  let inputs =
    ref
      [ Some (Ok (Hl_application.Command.Place_order order))
      ; Some (Ok Hl_application.Command.Quit)
      ; None
      ]
  in
  let replies = ref [] in
  let module Interaction = struct
    let read () =
      match !inputs with
      | [] -> None
      | input :: rest ->
        inputs := rest;
        input
    ;;

    let write reply = replies := reply :: !replies
  end
  in
  let module Application =
    Hl_application.Repl.Make (Interaction) (Hl_paper.Order_submission)
      (Hl_paper.Read_queries)
      (Ready_preflight)
  in
  Application.run ();
  match List.rev !replies with
  | [ Hl_application.Reply.Previewed_order previewed; Hl_application.Reply.Goodbye ] ->
    Alcotest.(check bool)
      "preview is the requested order"
      true
      (Hl_domain.Order.equal order previewed)
  | _ -> Alcotest.fail "REPL did not preview the order and then stop"
;;

let test_repl_dispatches_read_commands () =
  let wallet =
    match Hl_domain.Wallet.of_string "0x2222222222222222222222222222222222222222" with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture wallet should parse"
  in
  let wallet_summary = Hl_domain.Wallet_summary.create ~wallet ~balances:[] in
  let account_summary = Hl_domain.Account_summary.create ~wallet ~positions:[] in
  let pair_quote =
    match
      Hl_domain.Pair_quote.create
        ~market:(market "BTC")
        ~mid:(price "30000")
        ~size_decimals:3
    with
    | Ok quote -> quote
    | Error _ -> Alcotest.fail "fixture pair quote should construct"
  in
  let inputs =
    ref
      [ Some (Ok (Hl_application.Command.Show_wallet wallet))
      ; Some (Ok (Hl_application.Command.Show_account wallet))
      ; Some (Ok (Hl_application.Command.Show_pair (market "BTC")))
      ; Some (Ok Hl_application.Command.Quit)
      ; None
      ]
  in
  let replies = ref [] in
  let module Interaction = struct
    let read () =
      match !inputs with
      | [] -> None
      | input :: rest ->
        inputs := rest;
        input
    ;;

    let write reply = replies := reply :: !replies
  end
  in
  let module Queries = struct
    let wallet_summary _ = Ok wallet_summary
    let account_summary _ = Ok account_summary
    let pair_quote _ = Ok pair_quote
  end
  in
  let module Session =
    Hl_application.Repl.Make (Interaction) (Hl_paper.Order_submission) (Queries)
      (Ready_preflight)
  in
  Session.run ();
  match List.rev !replies with
  | [ Hl_application.Reply.Wallet_shown wallet_result
    ; Hl_application.Reply.Account_shown account_result
    ; Hl_application.Reply.Pair_shown pair_result
    ; Hl_application.Reply.Goodbye
    ] ->
    Alcotest.(check bool)
      "wallet query result"
      true
      (Hl_domain.Wallet_summary.equal wallet_summary wallet_result);
    Alcotest.(check bool)
      "account query result"
      true
      (Hl_domain.Account_summary.equal account_summary account_result);
    Alcotest.(check bool)
      "pair query result"
      true
      (Hl_domain.Pair_quote.equal pair_quote pair_result)
  | _ -> Alcotest.fail "REPL did not dispatch all wallet, account, and pair queries"
;;

let test_repl_blocks_commands_after_failed_preflight () =
  let reads = ref 0 in
  let replies = ref [] in
  let module Interaction = struct
    let read () =
      incr reads;
      Some (Ok Hl_application.Command.Quit)
    ;;

    let write reply = replies := reply :: !replies
  end
  in
  let module Failed_preflight = struct
    let run ~report =
      report "decrypting key";
      Error "key validation failed"
    ;;
  end
  in
  let module Session =
    Hl_application.Repl.Make (Interaction) (Hl_paper.Order_submission)
      (Hl_paper.Read_queries)
      (Failed_preflight)
  in
  Session.run ();
  Alcotest.(check int) "no command is read before passing preflight" 0 !reads;
  match List.rev !replies with
  | [ Hl_application.Reply.Preflight_step "decrypting key"
    ; Hl_application.Reply.Preflight_failed "key validation failed"
    ] -> ()
  | _ -> Alcotest.fail "failed preflight did not stop the REPL before command input"
;;

let test_official_sdk_fixture () =
  let fixture = Yojson.Safe.from_file "fixtures/python_sdk_0_24_0.json" in
  let field name fields = List.assoc_opt name fields in
  match fixture with
  | `Assoc fields ->
    (match
       ( field "sdk" fields
       , field "version" fields
       , field "vectors" fields
       , field "vault_vectors" fields )
     with
     | ( Some (`String "hyperliquid-dex/hyperliquid-python-sdk")
       , Some (`String "0.24.0")
       , Some (`List vectors)
       , Some (`List vault_vectors) ) ->
       let names =
         List.map
           (function
             | `Assoc vector_fields ->
               (match field "name" vector_fields with
                | Some (`String name) -> name
                | _ -> Alcotest.fail "SDK vector has no name")
             | _ -> Alcotest.fail "SDK vector is not an object")
           vectors
       in
       let expected_names =
         [ "order"
         ; "bulk_orders"
         ; "modify_order"
         ; "bulk_modify_orders_new"
         ; "market_open"
         ; "market_close"
         ; "cancel"
         ; "cancel_by_cloid"
         ; "bulk_cancel"
         ; "bulk_cancel_by_cloid"
         ; "schedule_cancel"
         ; "update_leverage"
         ; "update_isolated_margin"
         ; "set_referrer"
         ; "create_sub_account"
         ; "usd_class_transfer"
         ; "send_asset"
         ; "sub_account_transfer"
         ; "sub_account_spot_transfer"
         ; "vault_usd_transfer"
         ; "usd_transfer"
         ; "spot_transfer"
         ; "token_delegate"
         ; "withdraw_from_bridge"
         ; "approve_agent"
         ; "approve_builder_fee"
         ; "convert_to_multi_sig_user"
         ; "multi_sig"
         ; "agent_enable_dex_abstraction"
         ; "agent_set_abstraction"
         ; "user_dex_abstraction"
         ; "user_set_abstraction"
         ; "noop"
         ; "info_user_state"
         ; "info_spot_user_state"
         ; "info_open_orders"
         ; "info_frontend_open_orders"
         ; "info_all_mids"
         ; "info_user_fills"
         ; "info_user_fills_by_time"
         ; "info_meta"
         ; "info_spot_meta"
         ]
       in
       Alcotest.(check (list string)) "official SDK vector inventory" expected_names names;
       let configured_vault_names =
         List.map
           (function
             | `Assoc vector_fields ->
               (match field "name" vector_fields with
                | Some (`String name) -> name
                | _ -> Alcotest.fail "configured-vault vector has no name")
             | _ -> Alcotest.fail "configured-vault vector is not an object")
           vault_vectors
       in
       Alcotest.(check (list string))
         "official configured-vault vector inventory"
         [ "vault_order"
         ; "vault_set_referrer"
         ; "vault_create_sub_account"
         ; "vault_usd_class_transfer"
         ; "vault_send_asset"
         ; "vault_sub_account_transfer"
         ; "vault_sub_account_spot_transfer"
         ; "vault_vault_usd_transfer"
         ; "vault_multi_sig"
         ; "vault_noop"
         ]
         configured_vault_names;
       let order_vector =
         List.find_opt
           (function
             | `Assoc vector_fields -> field "name" vector_fields = Some (`String "order")
             | _ -> false)
           vectors
       in
       (match order_vector with
        | Some (`Assoc vector_fields) ->
          (match field "returned" vector_fields with
           | Some (`Assoc returned_fields) ->
             (match field "payload" returned_fields with
              | Some (`Assoc payload_fields) ->
                (match field "signature" payload_fields with
                 | Some (`Assoc signature_fields) ->
                   Alcotest.(check (option string))
                     "SDK r signature"
                     (Some
                        "0xc3217d5b97eaf7c2c56a4a25903dab2d7d40e72ad73b6c464d2ce4203fcc3b23")
                     (match field "r" signature_fields with
                      | Some (`String value) -> Some value
                      | _ -> None)
                 | _ -> Alcotest.fail "SDK order vector has no signature")
              | _ -> Alcotest.fail "SDK order vector has no request payload")
           | _ -> Alcotest.fail "SDK order vector has no returned request")
        | _ -> Alcotest.fail "SDK order vector is missing")
     | _ -> Alcotest.fail "SDK fixture metadata is invalid")
  | _ -> Alcotest.fail "SDK fixture root is not an object"
;;

let json_field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None
;;

let json_string name json =
  match json_field name json with
  | Some (`String value) -> value
  | _ -> Alcotest.fail ("missing string field " ^ name)
;;

let json_object name json =
  match json_field name json with
  | Some (`Assoc fields) -> fields
  | _ -> Alcotest.fail ("missing object field " ^ name)
;;

let fixture () = Yojson.Safe.from_file "fixtures/python_sdk_0_24_0.json"

let fixture_vectors () =
  match json_field "vectors" (fixture ()) with
  | Some (`List vectors) -> vectors
  | _ -> Alcotest.fail "fixture has no vector list"
;;

let fixture_vault_vectors () =
  match json_field "vault_vectors" (fixture ()) with
  | Some (`List vectors) -> vectors
  | _ -> Alcotest.fail "fixture has no configured-vault vector list"
;;

let vector_name vector = json_string "name" vector

let find_vector name =
  match
    List.find_opt
      (fun vector -> String.equal (vector_name vector) name)
      (fixture_vectors ())
  with
  | Some vector -> vector
  | None -> Alcotest.fail ("missing SDK vector " ^ name)
;;

let canonical_json =
  let rec normalize = function
    | `Assoc fields ->
      `Assoc
        (List.map (fun (name, value) -> name, normalize value) fields
         |> List.sort (fun (left, _) (right, _) -> String.compare left right))
    | `List values -> `List (List.map normalize values)
    | value -> value
  in
  fun value -> Yojson.Safe.to_string (normalize value)
;;

let check_json test_name expected actual =
  let expected = canonical_json expected in
  let actual = canonical_json actual in
  if not (String.equal expected actual)
  then (
    let rec first_difference index =
      if index >= min (String.length expected) (String.length actual)
      then index
      else if String.get expected index = String.get actual index
      then first_difference (index + 1)
      else index
    in
    let index = first_difference 0 in
    Alcotest.fail
      (Printf.sprintf
         "%s (lengths %d/%d, first difference %d)\nexpected: %S\nactual:   %S"
         test_name
         (String.length expected)
         (String.length actual)
         index
         expected
         actual))
;;

let exchange_operations =
  [ "order"
  ; "bulk_orders"
  ; "modify_order"
  ; "bulk_modify_orders_new"
  ; "market_open"
  ; "market_close"
  ; "cancel"
  ; "cancel_by_cloid"
  ; "bulk_cancel"
  ; "bulk_cancel_by_cloid"
  ; "schedule_cancel"
  ; "update_leverage"
  ; "update_isolated_margin"
  ; "set_referrer"
  ; "create_sub_account"
  ; "usd_class_transfer"
  ; "send_asset"
  ; "sub_account_transfer"
  ; "sub_account_spot_transfer"
  ; "vault_usd_transfer"
  ; "usd_transfer"
  ; "spot_transfer"
  ; "token_delegate"
  ; "withdraw_from_bridge"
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

let market_catalog market =
  match market with
  | "BTC" -> Some (0, 3)
  | "ETH" -> Some (1, 4)
  | _ -> None
;;

let sdk_context () =
  let wallet_address =
    match Hl_domain.Wallet.of_string (json_string "wallet_address" (fixture ())) with
    | Ok address -> address
    | Error _ -> Alcotest.fail "fixture wallet address is invalid"
  in
  { Hl_hyperliquid.Exchange_action.network = Hl_hyperliquid.Network.Testnet
  ; wallet_address
  ; vault_address = None
  ; nonce = 1_700_000_000_000L
  ; market_catalog
  }
;;

let sdk_payload returned =
  let returned =
    match returned with
    | `List (request :: _) -> request
    | value -> value
  in
  match json_field "payload" returned with
  | Some (`Assoc fields) -> `Assoc fields
  | _ -> Alcotest.fail "SDK exchange vector has no payload"
;;

let sdk_response = function
  | `List (response :: _) -> response
  | value -> value
;;

let test_sdk_exchange_action_parity () =
  List.iter
    (fun name ->
       let vector = find_vector name in
       match json_field "request" vector with
       | None -> Alcotest.fail ("SDK vector has no request: " ^ name)
       | Some request ->
         (match
            Hl_hyperliquid.Exchange_action.of_sdk_call
              ~context:(sdk_context ())
              ~name
              ~request
          with
          | Error _ -> Alcotest.fail ("could not encode SDK action " ^ name)
          | Ok action ->
            let sdk_returned = Option.get (json_field "returned" vector) in
            check_json
              (name ^ " SDK returned path")
              (`String "/exchange")
              (Option.get (json_field "path" (sdk_response sdk_returned)));
            let expected_payload = sdk_payload sdk_returned in
            let expected_action =
              match json_field "action" expected_payload with
              | Some value -> value
              | None -> Alcotest.fail ("SDK payload has no action: " ^ name)
            in
            check_json
              (name ^ " wire action")
              expected_action
              (Hl_hyperliquid.Exchange_action.to_json action);
            let signature_fields = json_object "signature" expected_payload in
            let signature =
              match
                Hl_hyperliquid.Signature.create
                  ~r:(json_string "r" (`Assoc signature_fields))
                  ~s:(json_string "s" (`Assoc signature_fields))
                  ~v:
                    (match List.assoc_opt "v" signature_fields with
                     | Some (`Int value) -> value
                     | _ -> Alcotest.fail "fixture signature has no recovery id")
              with
              | Ok value -> value
              | Error _ -> Alcotest.fail "fixture signature was rejected"
            in
            let nonce =
              match
                List.assoc_opt
                  "nonce"
                  (match expected_payload with
                   | `Assoc xs -> xs
                   | _ -> [])
              with
              | Some (`Int value) -> Int64.of_int value
              | Some (`Intlit value) -> Int64.of_string value
              | _ -> Alcotest.fail "fixture request has no nonce"
            in
            let vault_address =
              match
                List.assoc_opt
                  "vaultAddress"
                  (match expected_payload with
                   | `Assoc xs -> xs
                   | _ -> [])
              with
              | Some `Null | None -> None
              | Some (`String value) -> Some value
              | _ -> Alcotest.fail "invalid fixture vault address"
            in
            let expires_after =
              match
                List.assoc_opt
                  "expiresAfter"
                  (match expected_payload with
                   | `Assoc xs -> xs
                   | _ -> [])
              with
              | Some `Null | None -> None
              | Some (`Int value) -> Some (Int64.of_int value)
              | Some (`Intlit value) -> Some (Int64.of_string value)
              | _ -> Alcotest.fail "invalid fixture expiration"
            in
            let actual_payload =
              Hl_hyperliquid.Exchange_request.payload
                (Hl_hyperliquid.Exchange_request.create
                   ~action:(Hl_hyperliquid.Exchange_action.to_json action)
                   ~nonce
                   ~signature
                   ~vault_address
                   ~expires_after)
            in
            check_json (name ^ " SDK returned request") expected_payload actual_payload))
    exchange_operations
;;

let fixture_int64 field object_value =
  match json_field field object_value with
  | Some (`Int value) -> Int64.of_int value
  | Some (`Intlit value) -> Int64.of_string value
  | _ -> Alcotest.fail ("missing integer field " ^ field)
;;

let fixture_optional_int64 field object_value =
  match json_field field object_value with
  | Some `Null | None -> None
  | Some (`Int value) -> Some (Int64.of_int value)
  | Some (`Intlit value) -> Some (Int64.of_string value)
  | _ -> Alcotest.fail ("invalid optional integer field " ^ field)
;;

let hex_of_bytes bytes =
  let alphabet = "0123456789abcdef" in
  let output = Bytes.create (Bytes.length bytes * 2) in
  for index = 0 to Bytes.length bytes - 1 do
    let value = Char.code (Bytes.get bytes index) in
    Bytes.set output (index * 2) alphabet.[value lsr 4];
    Bytes.set output ((index * 2) + 1) alphabet.[value land 0x0f]
  done;
  Bytes.to_string output
;;

let typed_hash ~type_name fields message =
  match Hl_hyperliquid.Typed_data.struct_hash ~type_name fields message with
  | Ok hash -> hex_of_bytes hash
  | Error error -> Alcotest.fail (Hl_hyperliquid.Typed_data.error_to_string error)
;;

let test_keccak_and_key_derivation () =
  Alcotest.(check string)
    "Ethereum Keccak-256 empty-string vector"
    "c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
    (Hl_hyperliquid.Keccak256.digest "" |> Bytes.of_string |> hex_of_bytes);
  Alcotest.(check string)
    "Ethereum Keccak-256 multi-block vector"
    "0cf483687d772e885320bc93f0f9537f67aa3fbb12abb5053a87a170a11d6c74"
    (Hl_hyperliquid.Keccak256.digest (String.make 160 'x')
     |> Bytes.of_string
     |> hex_of_bytes);
  Alcotest.(check string)
    "Ethereum Keccak-256 varied multi-block vector"
    "b09d02588b984210a0c37dbc240112b14b62c472aeca91f747323f2f71104c8c"
    (Hl_hyperliquid.Keccak256.digest (String.init 160 Char.chr)
     |> Bytes.of_string
     |> hex_of_bytes);
  let key =
    match Hl_hyperliquid.Ethereum_key.of_private_key_hex ("0x" ^ String.make 64 '1') with
    | Ok key -> key
    | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error)
  in
  let identity = Hl_hyperliquid.Ethereum_key.identity key in
  Alcotest.(check string)
    "SDK derived address"
    "0x19e7e376e7c213b7e7e7e46cc70a5dd086daff2a"
    (Hl_domain.Wallet.to_string identity.address);
  Alcotest.(check string)
    "SDK derived complete uncompressed public key"
    "0x044f355bdcb7cc0af728ef3cceb9615d90684bb5b2ca5f859ab0f0b704075871aa385b6b1b8ead809ca67454d9683fcf2ba03456d6fe2c4abe2b07f0fbdbb2f1c1"
    identity.public_key
;;

let test_typed_data_vectors () =
  let module Typed_data = Hl_hyperliquid.Typed_data in
  let uint256_field = { Typed_data.name = "chainId"; kind = Typed_data.Uint256 } in
  Alcotest.(check string)
    "canonical EIP-712 type declaration"
    "T(uint256 chainId)"
    (Typed_data.encode_type "T" [ uint256_field ]);
  Alcotest.(check string)
    "uint256 ABI word"
    "0000000000000000000000000000000000000000000000000000000000000539"
    (match Typed_data.encode_value uint256_field (`Int 1337) with
     | Ok value -> hex_of_bytes value
     | Error error -> Alcotest.fail (Typed_data.error_to_string error));
  Alcotest.(check string)
    "string EIP-712 field hash"
    "1b29f95d9cfd351f7935e0d7ba8812c72c0b15503bdb30d967aca40983ce16e1"
    (typed_hash
       ~type_name:"T"
       [ { name = "name"; kind = Typed_data.String } ]
       (`Assoc [ "name", `String "Exchange" ]));
  Alcotest.(check string)
    "address EIP-712 field hash"
    "d45f1a4c15c53a1eff1c4dfd258946fdfa873dd58470aa61aa62cd29bed25c61"
    (typed_hash
       ~type_name:"T"
       [ { name = "addr"; kind = Typed_data.Address } ]
       (`Assoc [ "addr", `String "0x0000000000000000000000000000000000000000" ]));
  Alcotest.(check string)
    "Exchange domain separator"
    "d79297fcdf2ffcd4ae223d01edaa2ba214ff8f401d7c9300d995d17c82aa4040"
    (typed_hash
       ~type_name:"EIP712Domain"
       [ { name = "name"; kind = Typed_data.String }
       ; { name = "version"; kind = Typed_data.String }
       ; { name = "chainId"; kind = Typed_data.Uint256 }
       ; { name = "verifyingContract"; kind = Typed_data.Address }
       ]
       (`Assoc
           [ "name", `String "Exchange"
           ; "version", `String "1"
           ; "chainId", `Int 1337
           ; "verifyingContract", `String "0x0000000000000000000000000000000000000000"
           ]));
  Alcotest.(check string)
    "L1 Agent struct hash"
    "c7544ae122c9e5a564c2a19fd8504e5f491548f76231882431af1554379d9da8"
    (typed_hash
       ~type_name:"Agent"
       [ { name = "source"; kind = Typed_data.String }
       ; { name = "connectionId"; kind = Typed_data.Bytes32 }
       ]
       (`Assoc
           [ "source", `String "b"
           ; ( "connectionId"
             , `String
                 "0x61d3cdc9633fadd8b18a9e08fa5c19b457674645cadc9c32747ab121d5a22601" )
           ]))
;;

let test_key_store_validation_and_round_trip () =
  let encrypted_record = ref None in
  let encryption_calls = ref 0 in
  let module Fake_gpg = struct
    type error = string

    let encrypt ~path:_ ~plaintext =
      incr encryption_calls;
      encrypted_record := Some (Bytes.copy plaintext);
      Ok ()
    ;;

    let decrypt ~path:_ =
      match !encrypted_record with
      | Some contents -> Ok (Bytes.copy contents)
      | None -> Error "no fixture was encrypted"
    ;;

    let error_to_string error = error
  end
  in
  let module Store = Hl_hyperliquid.Key_store.Make (Fake_gpg) in
  let key =
    match Hl_hyperliquid.Ethereum_key.of_private_key_hex ("0x" ^ String.make 64 '1') with
    | Ok key -> key
    | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error)
  in
  let expected = Hl_hyperliquid.Ethereum_key.identity key in
  let rejected =
    Store.store
      ~path:"unused.gpg"
      ~private_key_hex:("0x" ^ String.make 64 '1')
      ~expected_address:"0x0000000000000000000000000000000000000001"
      ~expected_public_key:expected.public_key
  in
  (match rejected with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "mismatched expected address was accepted");
  Alcotest.(check int) "validation precedes encryption" 0 !encryption_calls;
  let rejected_public_key =
    let public_key = expected.public_key in
    let final_digit = String.length public_key - 1 in
    let replacement =
      match public_key.[final_digit] with
      | '0' -> '1'
      | _ -> '0'
    in
    Store.store
      ~path:"unused.gpg"
      ~private_key_hex:("0x" ^ String.make 64 '1')
      ~expected_address:(Hl_domain.Wallet.to_string expected.address)
      ~expected_public_key:
        (String.sub public_key 0 final_digit ^ String.make 1 replacement)
  in
  (match rejected_public_key with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "mismatched expected public key was accepted");
  Alcotest.(check int) "public key validation precedes encryption" 0 !encryption_calls;
  (match
     Store.store
       ~path:"unused.gpg"
       ~private_key_hex:("0x" ^ String.make 64 '1')
       ~expected_address:(Hl_domain.Wallet.to_string expected.address)
       ~expected_public_key:expected.public_key
   with
   | Ok stored_identity ->
     Alcotest.(check string)
       "stored key address"
       (Hl_domain.Wallet.to_string expected.address)
       (Hl_domain.Wallet.to_string stored_identity.address)
   | Error error -> Alcotest.fail (Store.error_to_string error));
  Alcotest.(check int) "one encrypted record written" 1 !encryption_calls;
  match Store.load ~path:"unused.gpg" ~report:(fun _ -> ()) with
  | Error error -> Alcotest.fail (Store.error_to_string error)
  | Ok loaded_key ->
    Alcotest.(check string)
      "loaded address rederived and validated"
      (Hl_domain.Wallet.to_string expected.address)
      (Hl_domain.Wallet.to_string
         (Hl_hyperliquid.Ethereum_key.identity loaded_key).address)
;;

let test_sdk_signature_parity () =
  let module Test_store = struct
    type error = string

    let load ~path:_ ~report:_ =
      match
        Hl_hyperliquid.Ethereum_key.of_private_key_hex ("0x" ^ String.make 64 '1')
      with
      | Ok key -> Ok key
      | Error error -> Error (Hl_hyperliquid.Ethereum_key.error_to_string error)
    ;;

    let error_to_string error = error
  end
  in
  let module Test_signer = Hl_hyperliquid.Local_signer.Make (Test_store) in
  (match Test_signer.preflight ~path:"test-fixture" ~report:(fun _ -> ()) with
   | Ok () -> ()
   | Error error -> Alcotest.fail (Test_signer.error_to_string error));
  List.iter
    (fun name ->
       let vector = find_vector name in
       let request = Option.get (json_field "request" vector) in
       let expected_payload = sdk_payload (Option.get (json_field "returned" vector)) in
       let action =
         match
           Hl_hyperliquid.Exchange_action.of_sdk_call
             ~context:(sdk_context ())
             ~name
             ~request
         with
         | Ok action -> Hl_hyperliquid.Exchange_action.to_json action
         | Error (Hl_hyperliquid.Exchange_action.Unknown_operation value) ->
           Alcotest.fail ("unknown fixture action: " ^ value)
         | Error (Hl_hyperliquid.Exchange_action.Invalid_request value) ->
           Alcotest.fail ("invalid fixture action: " ^ value)
         | Error (Hl_hyperliquid.Exchange_action.Unknown_market value) ->
           Alcotest.fail ("unknown fixture market: " ^ value)
       in
       let signing_vault_address =
         match name with
         | "multi_sig" ->
           (match json_field "vault_address" request with
            | Some (`String value) -> Some value
            | _ -> None)
         | _ ->
           (match json_field "vaultAddress" expected_payload with
            | Some (`String value) -> Some value
            | _ -> None)
       in
       let digest =
         match
           Hl_hyperliquid.Hyperliquid_signing.digest
             ~network:Hl_hyperliquid.Network.Testnet
             ~nonce:(fixture_int64 "nonce" expected_payload)
             ~vault_address:signing_vault_address
             ~expires_after:(fixture_optional_int64 "expiresAfter" expected_payload)
             ~action
         with
         | Ok digest -> hex_of_bytes digest
         | Error error ->
           Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error)
       in
       (match name with
        | "order" ->
          let action_hash =
            match
              Hl_hyperliquid.Hyperliquid_signing.action_hash
                ~nonce:(fixture_int64 "nonce" expected_payload)
                ~vault_address:signing_vault_address
                ~expires_after:(fixture_optional_int64 "expiresAfter" expected_payload)
                action
            with
            | Ok hash -> hex_of_bytes hash
            | Error error ->
              Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error)
          in
          Alcotest.(check string)
            "official SDK action hash"
            "61d3cdc9633fadd8b18a9e08fa5c19b457674645cadc9c32747ab121d5a22601"
            action_hash;
          let encoded_action =
            match Hl_hyperliquid.Msgpack.encode action with
            | Ok encoded -> hex_of_bytes encoded
            | Error error -> Alcotest.fail (Hl_hyperliquid.Msgpack.error_to_string error)
          in
          Alcotest.(check string)
            "official SDK MessagePack order action"
            "83a474797065a56f72646572a66f72646572739186a16100a162c3a170a733303030302e35a173a5302e303132a172c3a17481a56c696d697481a3746966a3477463a867726f7570696e67a26e61"
            encoded_action;
          Alcotest.(check string)
            "official SDK order EIP-712 digest"
            "55b2b4c721a8da332daea4141de562f501e8a43650745af400813551ca0a1b25"
            digest
        | _ -> ());
       let signature =
         match
           Test_signer.sign
             ~network:Hl_hyperliquid.Network.Testnet
             ~nonce:(fixture_int64 "nonce" expected_payload)
             ~vault_address:signing_vault_address
             ~expires_after:(fixture_optional_int64 "expiresAfter" expected_payload)
             ~action
         with
         | Ok signature -> signature
         | Error error -> Alcotest.fail (Test_signer.error_to_string error)
       in
       check_json
         (name ^ " SDK signature")
         (Option.get (json_field "signature" expected_payload))
         (Hl_hyperliquid.Signature.to_json signature))
    exchange_operations
;;

let info_queries =
  [ "info_user_state"
  ; "info_spot_user_state"
  ; "info_open_orders"
  ; "info_frontend_open_orders"
  ; "info_all_mids"
  ; "info_user_fills"
  ; "info_user_fills_by_time"
  ; "info_meta"
  ; "info_spot_meta"
  ]
;;

let test_sdk_info_query_parity () =
  List.iter
    (fun name ->
       let vector = find_vector name in
       let request = Option.get (json_field "request" vector) in
       match Hl_hyperliquid.Info_query.of_sdk_call ~name ~request with
       | Error _ -> Alcotest.fail ("could not encode SDK info query " ^ name)
       | Ok query ->
         let expected_wire = Option.get (json_field "wire" vector) in
         check_json
           (name ^ " path")
           (`String "/info")
           (`String (Hl_hyperliquid.Info_query.path query));
         check_json
           (name ^ " query")
           (Option.get (json_field "payload" expected_wire))
           (Hl_hyperliquid.Info_query.to_json query))
    info_queries
;;

let command_vector name =
  match json_field "commands" (fixture ()) with
  | Some (`List commands) ->
    (match
       List.find_opt (fun command -> String.equal (vector_name command) name) commands
     with
     | Some command -> command
     | None -> Alcotest.fail ("missing command vector " ^ name))
  | _ -> Alcotest.fail "fixture has no command vectors"
;;

let wallet_summary_json summary =
  `Assoc
    [ ( "address"
      , `String (Hl_domain.Wallet.to_string (Hl_domain.Wallet_summary.wallet summary)) )
    ; ( "balances"
      , `List
          (List.map
             (fun balance ->
                `Assoc
                  [ "token", `String (Hl_domain.Wallet_summary.token balance)
                  ; ( "total"
                    , `String
                        (Hl_domain.Decimal.to_string
                           (Hl_domain.Wallet_summary.total balance)) )
                  ; ( "hold"
                    , `String
                        (Hl_domain.Decimal.to_string
                           (Hl_domain.Wallet_summary.hold balance)) )
                  ])
             (Hl_domain.Wallet_summary.balances summary)) )
    ]
;;

let account_summary_json summary =
  `Assoc
    [ ( "address"
      , `String (Hl_domain.Wallet.to_string (Hl_domain.Account_summary.wallet summary)) )
    ; ( "positions"
      , `List
          (List.map
             (fun position ->
                `Assoc
                  [ ( "market"
                    , `String
                        (Hl_domain.Market.to_string
                           (Hl_domain.Account_summary.market position)) )
                  ; ( "size"
                    , `String
                        (Hl_domain.Decimal.to_string
                           (Hl_domain.Account_summary.size position)) )
                  ; ( "entry_price"
                    , match Hl_domain.Account_summary.entry_price position with
                      | None -> `Null
                      | Some price -> `String (Hl_domain.Price.to_string price) )
                  ])
             (Hl_domain.Account_summary.positions summary)) )
    ]
;;

let pair_quote_json quote =
  `Assoc
    [ "market", `String (Hl_domain.Market.to_string (Hl_domain.Pair_quote.market quote))
    ; "mid", `String (Hl_domain.Price.to_string (Hl_domain.Pair_quote.mid quote))
    ; "size_decimals", `Int (Hl_domain.Pair_quote.size_decimals quote)
    ]
;;

let test_sdk_wallet_account_pair_command_parity () =
  let pending_calls = ref [] in
  let module Transport = struct
    type error = string

    let post ~uri:_ ~path ~body =
      match !pending_calls with
      | [] -> Error "unexpected info request"
      | call :: rest ->
        pending_calls := rest;
        let wire = Option.get (json_field "wire" call) in
        check_json
          "command SDK request path"
          (Option.get (json_field "path" wire))
          (`String path);
        check_json
          "command SDK request body"
          (Option.get (json_field "payload" wire))
          body;
        Ok (Option.get (json_field "returned" call))
    ;;

    let error_to_string error = error
  end
  in
  let module Config = struct
    let network = Hl_hyperliquid.Network.Testnet
  end
  in
  let module Queries = Hl_hyperliquid.Live_read_queries.Make (Transport) (Config) in
  let check_calls_consumed name =
    Alcotest.(check int)
      (name ^ " consumed official SDK calls")
      0
      (List.length !pending_calls)
  in
  let load_calls vector =
    match json_field "calls" vector with
    | Some (`List calls) -> pending_calls := calls
    | _ -> Alcotest.fail "command fixture has no SDK calls"
  in
  let wallet_vector = command_vector "wallet" in
  load_calls wallet_vector;
  let wallet_request = Option.get (json_field "request" wallet_vector) in
  let wallet =
    match Hl_domain.Wallet.of_string (json_string "address" wallet_request) with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture wallet address is invalid"
  in
  (match Queries.wallet_summary wallet with
   | Ok summary ->
     check_json
       "wallet command result"
       (Option.get (json_field "returned" wallet_vector))
       (wallet_summary_json summary)
   | Error error -> Alcotest.fail (Hl_ports.Read_queries.error_to_string error));
  check_calls_consumed "wallet";
  let account_vector = command_vector "account" in
  load_calls account_vector;
  let account_request = Option.get (json_field "request" account_vector) in
  let account_wallet =
    match Hl_domain.Wallet.of_string (json_string "address" account_request) with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture account address is invalid"
  in
  (match Queries.account_summary account_wallet with
   | Ok summary ->
     check_json
       "account command result"
       (Option.get (json_field "returned" account_vector))
       (account_summary_json summary)
   | Error error -> Alcotest.fail (Hl_ports.Read_queries.error_to_string error));
  check_calls_consumed "account";
  let pair_vector = command_vector "pair" in
  load_calls pair_vector;
  let pair_request = Option.get (json_field "request" pair_vector) in
  let pair = market (json_string "market" pair_request) in
  (match Queries.pair_quote pair with
   | Ok quote ->
     check_json
       "pair command result"
       (Option.get (json_field "returned" pair_vector))
       (pair_quote_json quote)
   | Error error -> Alcotest.fail (Hl_ports.Read_queries.error_to_string error));
  check_calls_consumed "pair"
;;

let test_live_exchange_uses_capabilities () =
  let vector = find_vector "order" in
  let request = Option.get (json_field "request" vector) in
  let action =
    match
      Hl_hyperliquid.Exchange_action.of_sdk_call
        ~context:(sdk_context ())
        ~name:"order"
        ~request
    with
    | Ok action -> action
    | Error _ -> Alcotest.fail "could not build the fixture order"
  in
  let expected_payload = sdk_payload (Option.get (json_field "returned" vector)) in
  let expected_signature = json_object "signature" expected_payload in
  let sent = ref None in
  let module Transport = struct
    type error = string

    let post ~uri ~path ~body =
      sent := Some (uri, path, body);
      Ok (`String "accepted")
    ;;

    let error_to_string error = error
  end
  in
  let module Test_signer = struct
    type error = Hl_hyperliquid.Signature.error

    let sign ~network:_ ~nonce:_ ~vault_address:_ ~expires_after:_ ~action:_ =
      Hl_hyperliquid.Signature.create
        ~r:(json_string "r" (`Assoc expected_signature))
        ~s:(json_string "s" (`Assoc expected_signature))
        ~v:
          (match List.assoc_opt "v" expected_signature with
           | Some (`Int value) -> value
           | _ -> 0)
    ;;

    let error_to_string = function
      | Hl_hyperliquid.Signature.Invalid_r -> "bad r"
      | Hl_hyperliquid.Signature.Invalid_s -> "bad s"
      | Hl_hyperliquid.Signature.Invalid_v -> "bad v"
    ;;
  end
  in
  let module Fixed_clock = struct
    type error = string

    let now_ms () : (int64, error) result = Ok 1_700_000_000_000L
    let error_to_string error = error
  end
  in
  let module Client =
    Hl_hyperliquid.Live_exchange.Make (Transport) (Test_signer) (Fixed_clock)
  in
  (match Client.execute ~network:Hl_hyperliquid.Network.Testnet action with
   | Ok (`String "accepted") -> ()
   | Ok _ -> Alcotest.fail "live adapter returned an unexpected response"
   | Error _ -> Alcotest.fail "live adapter failed with injected capabilities");
  match !sent with
  | Some (uri, path, body) ->
    Alcotest.(check string) "testnet endpoint" "https://api.hyperliquid-testnet.xyz" uri;
    Alcotest.(check string) "exchange path" "/exchange" path;
    check_json "live signed body matches SDK vector" expected_payload body
  | None -> Alcotest.fail "live adapter did not call the injected transport"
;;

let test_live_sdk_call_shares_nonce () =
  let vector = find_vector "usd_transfer" in
  let expected_payload = sdk_payload (Option.get (json_field "returned" vector)) in
  let expected_signature = json_object "signature" expected_payload in
  let request = Option.get (json_field "request" vector) in
  let sent = ref None in
  let module Transport = struct
    type error = string

    let post ~uri:_ ~path:_ ~body =
      sent := Some body;
      Ok (`String "accepted")
    ;;

    let error_to_string error = error
  end
  in
  let module Test_signer = struct
    type error = Hl_hyperliquid.Signature.error

    let sign ~network:_ ~nonce:_ ~vault_address:_ ~expires_after:_ ~action:_ =
      Hl_hyperliquid.Signature.create
        ~r:(json_string "r" (`Assoc expected_signature))
        ~s:(json_string "s" (`Assoc expected_signature))
        ~v:
          (match List.assoc_opt "v" expected_signature with
           | Some (`Int value) -> value
           | _ -> 0)
    ;;

    let error_to_string = function
      | Hl_hyperliquid.Signature.Invalid_r -> "bad r"
      | Hl_hyperliquid.Signature.Invalid_s -> "bad s"
      | Hl_hyperliquid.Signature.Invalid_v -> "bad v"
    ;;
  end
  in
  let module Fixed_clock = struct
    type error = string

    let now_ms () : (int64, error) result = Ok 1_700_000_000_000L
    let error_to_string error = error
  end
  in
  let module Client =
    Hl_hyperliquid.Live_exchange.Make (Transport) (Test_signer) (Fixed_clock)
  in
  let wallet =
    match Hl_domain.Wallet.of_string (json_string "wallet_address" (fixture ())) with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture wallet address is invalid"
  in
  (match
     Client.execute_sdk_call
       ~network:Hl_hyperliquid.Network.Testnet
       ~wallet_address:wallet
       ~market_catalog
       ~name:"usd_transfer"
       ~request
       ()
   with
   | Ok (`String "accepted") -> ()
   | Ok _ -> Alcotest.fail "SDK call returned an unexpected response"
   | Error error -> Alcotest.fail (Client.error_to_string error));
  match !sent with
  | Some payload ->
    check_json
      "SDK call action and outer nonce match official vector"
      expected_payload
      payload
  | None -> Alcotest.fail "SDK call did not use the injected transport"
;;

let test_sdk_vault_vectors () =
  let module Test_store = struct
    type error = string

    let load ~path:_ ~report:_ =
      match
        Hl_hyperliquid.Ethereum_key.of_private_key_hex ("0x" ^ String.make 64 '1')
      with
      | Ok key -> Ok key
      | Error error -> Error (Hl_hyperliquid.Ethereum_key.error_to_string error)
    ;;

    let error_to_string error = error
  end
  in
  let module Test_signer = Hl_hyperliquid.Local_signer.Make (Test_store) in
  (match Test_signer.preflight ~path:"SDK-vault-fixture" ~report:(fun _ -> ()) with
   | Ok () -> ()
   | Error error -> Alcotest.fail (Test_signer.error_to_string error));
  let sent = ref None in
  let module Transport = struct
    type error = string

    let post ~uri ~path ~body =
      sent := Some (uri, path, body);
      Ok body
    ;;

    let error_to_string error = error
  end
  in
  let module Fixed_clock = struct
    type error = string

    let now_ms () : (int64, error) result = Ok 1_700_000_000_000L
    let error_to_string error = error
  end
  in
  let module Client =
    Hl_hyperliquid.Live_exchange.Make (Transport) (Test_signer) (Fixed_clock)
  in
  let wallet =
    match Hl_domain.Wallet.of_string (json_string "wallet_address" (fixture ())) with
    | Ok wallet -> wallet
    | Error _ -> Alcotest.fail "fixture wallet address is invalid"
  in
  List.iter
    (fun vector ->
       let operation = json_string "operation" vector in
       let request = Option.get (json_field "request" vector) in
       let vault_address = json_string "vault_address" vector in
       let expected_payload = sdk_payload (Option.get (json_field "returned" vector)) in
       sent := None;
       (match
          Client.execute_sdk_call
            ~network:Hl_hyperliquid.Network.Testnet
            ~wallet_address:wallet
            ~vault_address
            ~market_catalog
            ~name:operation
            ~request
            ()
        with
        | Ok response ->
          check_json (operation ^ " SDK response") expected_payload response
        | Error error -> Alcotest.fail (Client.error_to_string error));
       match !sent with
       | Some (uri, path, body) ->
         Alcotest.(check string)
           (operation ^ " testnet endpoint")
           "https://api.hyperliquid-testnet.xyz"
           uri;
         Alcotest.(check string) (operation ^ " exchange path") "/exchange" path;
         check_json (operation ^ " signed SDK vault body") expected_payload body
       | None -> Alcotest.fail (operation ^ " made no HTTP request"))
    (fixture_vault_vectors ())
;;

let test_live_order_submission_port () =
  let vector = find_vector "market_open" in
  let expected_payload = sdk_payload (Option.get (json_field "returned" vector)) in
  let expected_signature = json_object "signature" expected_payload in
  let sent = ref None in
  let module Transport = struct
    type error = string

    let post ~uri:_ ~path:_ ~body =
      sent := Some body;
      Ok (`Assoc [ "status", `String "ok" ])
    ;;

    let error_to_string error = error
  end
  in
  let module Test_signer = struct
    type error = Hl_hyperliquid.Signature.error

    let sign ~network:_ ~nonce:_ ~vault_address:_ ~expires_after:_ ~action:_ =
      Hl_hyperliquid.Signature.create
        ~r:(json_string "r" (`Assoc expected_signature))
        ~s:(json_string "s" (`Assoc expected_signature))
        ~v:
          (match List.assoc_opt "v" expected_signature with
           | Some (`Int value) -> value
           | _ -> 0)
    ;;

    let error_to_string = function
      | Hl_hyperliquid.Signature.Invalid_r -> "bad r"
      | Hl_hyperliquid.Signature.Invalid_s -> "bad s"
      | Hl_hyperliquid.Signature.Invalid_v -> "bad v"
    ;;
  end
  in
  let module Fixed_clock = struct
    type error = string

    let now_ms () : (int64, error) result = Ok 1_700_000_000_000L
    let error_to_string error = error
  end
  in
  let module Config = struct
    let network = Hl_hyperliquid.Network.Testnet

    let wallet_address =
      match Hl_domain.Wallet.of_string (json_string "wallet_address" (fixture ())) with
      | Ok address -> address
      | Error _ -> Alcotest.fail "fixture wallet address is invalid"
    ;;

    let vault_address = None
    let market_catalog = market_catalog
  end
  in
  let module Mid_prices = struct
    type error = string

    let mid_price _market =
      match Hl_domain.Price.of_string "30000" with
      | Ok value -> Ok value
      | Error _ -> Error "invalid fixture mid"
    ;;

    let error_to_string error = error
  end
  in
  let module Submission =
    Hl_hyperliquid.Live_order_submission.Make (Transport) (Test_signer) (Fixed_clock)
      (Config)
      (Mid_prices)
  in
  let order =
    Hl_domain.Order.create
      ~market:(market "BTC")
      ~side:Hl_domain.Side.Buy
      ~quantity:(quantity "0.012")
      ~kind:Hl_domain.Order_kind.Market
      ~position_effect:Hl_domain.Position_effect.May_open_or_close
  in
  (match Submission.submit order with
   | Ok Hl_ports.Order_submission.Submitted -> ()
   | Ok Hl_ports.Order_submission.Previewed ->
     Alcotest.fail "live adapter must report a successful exchange response"
   | Error error -> Alcotest.fail (Hl_ports.Order_submission.error_to_string error));
  match !sent with
  | Some payload ->
    check_json "live market order matches market_open SDK vector" expected_payload payload
  | None -> Alcotest.fail "live order-submission port did not call its transport"
;;

let () =
  Alcotest.run
    "Hyperliquid trading assistant"
    ([ ( "domain"
      , [ Alcotest.test_case "decimal examples" `Quick test_decimal_examples
        ; Alcotest.test_case "decimal rejections" `Quick test_decimal_rejections
        ; QCheck_alcotest.to_alcotest decimal_round_trip
        ; Alcotest.test_case
            "positive financial values"
            `Quick
            test_positive_financial_values
        ; Alcotest.test_case "market and enum values" `Quick test_market_and_enum_values
        ; Alcotest.test_case
            "wallet summary invariants"
            `Quick
            test_wallet_and_summary_invariants
        ; Alcotest.test_case "order observers" `Quick test_order_observers
        ] )
    ; ( "signing and key storage"
      , [ Alcotest.test_case
            "Ethereum Keccak and key derivation"
            `Quick
            test_keccak_and_key_derivation
        ; Alcotest.test_case "EIP-712 encoding vectors" `Quick test_typed_data_vectors
        ; Alcotest.test_case
            "key validation before encrypted storage"
            `Quick
            test_key_store_validation_and_round_trip
        ; Alcotest.test_case
            "official SDK signature parity"
            `Quick
            test_sdk_signature_parity
        ; Alcotest.test_case
            "official SDK configured-vault signing parity"
            `Quick
            test_sdk_vault_vectors
        ] )
    ; ( "interactive application"
      , [ Alcotest.test_case "terminal command parser" `Quick test_terminal_command_parser
        ; Alcotest.test_case
            "wallet account pair command parser"
            `Quick
            test_wallet_account_pair_command_parser
        ; Alcotest.test_case "paper submission" `Quick test_paper_submission
        ; Alcotest.test_case "REPL interpreter" `Quick test_repl_interprets_commands
        ; Alcotest.test_case
            "REPL read command dispatch"
            `Quick
            test_repl_dispatches_read_commands
        ; Alcotest.test_case
            "failed preflight stops command input"
            `Quick
            test_repl_blocks_commands_after_failed_preflight
        ; Alcotest.test_case "official SDK fixture" `Quick test_official_sdk_fixture
        ; Alcotest.test_case
            "SDK exchange action parity"
            `Quick
            test_sdk_exchange_action_parity
        ; Alcotest.test_case "SDK info query parity" `Quick test_sdk_info_query_parity
        ; Alcotest.test_case
            "SDK wallet account pair command parity"
            `Quick
            test_sdk_wallet_account_pair_command_parity
        ; Alcotest.test_case
            "live connector capabilities"
            `Quick
            test_live_exchange_uses_capabilities
        ; Alcotest.test_case
            "live SDK call shared nonce"
            `Quick
            test_live_sdk_call_shares_nonce
        ; Alcotest.test_case
            "live order-submission port"
            `Quick
            test_live_order_submission_port
        ] )
      ] @ Crypto_public_interface_tests.tests)
;;
