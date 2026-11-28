let decimal text =
  match Hl_domain.Decimal.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("invalid test decimal " ^ text)
;;

let market text =
  match Hl_domain.Market.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("invalid test market " ^ text)
;;

let price text =
  match Hl_domain.Price.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("invalid test price " ^ text)
;;

let quantity text =
  match Hl_domain.Quantity.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("invalid test quantity " ^ text)
;;

let wallet text =
  match Hl_domain.Wallet.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.fail ("invalid test wallet " ^ text)
;;

let test_decimal_interface () =
  let module Decimal = Hl_domain.Decimal in
  (match Decimal.of_string "" with
   | Error Decimal.Empty -> ()
   | _ -> Alcotest.fail "empty decimal did not report Empty");
  List.iter
    (fun text ->
       match Decimal.of_string text with
       | Error Decimal.Invalid_syntax -> ()
       | _ -> Alcotest.fail ("invalid decimal syntax was accepted: " ^ text))
    [ ".5"; "1."; "1e3"; " 1"; "--1" ];
  let zero = decimal "-0.000" in
  Alcotest.(check string) "zero canonical form" "0" (Decimal.to_string zero);
  Alcotest.(check bool) "zero sign is normalized" true (Decimal.sign zero = Decimal.Zero);
  Alcotest.(check bool)
    "negative sign"
    true
    (Decimal.sign (decimal "-0.5") = Decimal.Negative);
  Alcotest.(check bool)
    "positive sign"
    true
    (Decimal.sign (decimal "+0.5") = Decimal.Positive);
  Alcotest.(check int) "exact numeric ordering" 0 (Decimal.compare (decimal "1.2300") (decimal "1.23"));
  Alcotest.(check bool) "canonical values are equal" true (Decimal.equal (decimal "1.2300") (decimal "1.23"));
  Alcotest.(check string)
    "exact addition"
    "0.3"
    (Decimal.to_string (Decimal.add (decimal "0.1") (decimal "0.20")));
  Alcotest.(check string)
    "exact subtraction"
    "-1.25"
    (Decimal.to_string (Decimal.subtract (decimal "1.25") (decimal "2.5")));
  Alcotest.(check string)
    "exact multiplication"
    "-0.3"
    (Decimal.to_string (Decimal.multiply (decimal "-1.2") (decimal "0.25")));
  Alcotest.(check string) "absolute value" "2.5" (Decimal.to_string (Decimal.abs (decimal "-2.5")));
  Alcotest.(check string) "negation" "2.5" (Decimal.to_string (Decimal.negate (decimal "-2.5")));
  Alcotest.(check string)
    "significant ties round to even"
    "1.24"
    (match Decimal.round_significant ~digits:3 (decimal "1.235") with
     | Ok value -> Decimal.to_string value
     | Error _ -> Alcotest.fail "valid significant precision was rejected");
  Alcotest.(check string)
    "fractional ties round to even"
    "1.22"
    (match Decimal.round_places ~places:2 (decimal "1.225") with
     | Ok value -> Decimal.to_string value
     | Error _ -> Alcotest.fail "valid fractional precision was rejected");
  Alcotest.(check string)
    "negative fractional ties round symmetrically"
    "-1.22"
    (match Decimal.round_places ~places:2 (decimal "-1.225") with
     | Ok value -> Decimal.to_string value
     | Error _ -> Alcotest.fail "valid negative precision was rejected");
  List.iter
    (fun precision ->
       match Decimal.round_places ~places:precision (decimal "1.2") with
       | Error Decimal.Invalid_precision -> ()
       | Ok _ -> Alcotest.fail "invalid fractional precision was accepted")
    [ -1 ];
  List.iter
    (fun precision ->
       match Decimal.round_significant ~digits:precision (decimal "1.2") with
       | Error Decimal.Invalid_precision -> ()
       | Ok _ -> Alcotest.fail "invalid significant precision was accepted")
    [ 0; -1 ];
  Alcotest.(check string)
    "decimal formatter delegates to canonical text"
    "-1.25"
    (Format.asprintf "%a" Decimal.pp (decimal "-1.250"))
;;

let test_market_interface () =
  let module Market = Hl_domain.Market in
  (match Market.of_string "" with
   | Error Market.Empty -> ()
   | _ -> Alcotest.fail "empty market was not rejected");
  List.iter
    (fun text ->
       match Market.of_string text with
       | Error Market.Contains_whitespace -> ()
       | _ -> Alcotest.fail "whitespace in market name was not rejected")
    [ "BTC USD"; "BTC\tUSD"; "BTC\nUSD" ];
  let pair = market "xyz:TSLA" in
  Alcotest.(check string) "market spelling preserved" "xyz:TSLA" (Market.to_string pair);
  Alcotest.(check bool) "case-sensitive equal names" false (Market.equal pair (market "XYZ:TSLA"));
  Alcotest.(check string) "market formatter" "xyz:TSLA" (Format.asprintf "%a" Market.pp pair)
;;

let test_price_and_quantity_interfaces () =
  Alcotest.(check string)
    "price canonical spelling"
    "12.34"
    (match Hl_domain.Price.of_string "0012.3400" with
     | Ok value -> Hl_domain.Price.to_string value
     | Error _ -> Alcotest.fail "valid price was rejected");
  Alcotest.(check string)
    "quantity canonical spelling"
    "12.34"
    (match Hl_domain.Quantity.of_string "0012.3400" with
     | Ok value -> Hl_domain.Quantity.to_string value
     | Error _ -> Alcotest.fail "valid quantity was rejected");
  (match Hl_domain.Price.of_string "0" with
   | Error Hl_domain.Price.Not_positive -> ()
   | _ -> Alcotest.fail "zero price was accepted");
  (match Hl_domain.Quantity.of_string "-0.1" with
   | Error Hl_domain.Quantity.Not_positive -> ()
   | _ -> Alcotest.fail "negative quantity was accepted");
  (match Hl_domain.Price.of_string "1e3" with
   | Error (Hl_domain.Price.Decimal_error Hl_domain.Decimal.Invalid_syntax) -> ()
   | _ -> Alcotest.fail "price parse error did not retain the decimal cause");
  (match Hl_domain.Quantity.of_string "" with
   | Error (Hl_domain.Quantity.Decimal_error Hl_domain.Decimal.Empty) -> ()
   | _ -> Alcotest.fail "quantity parse error did not retain the decimal cause");
  let price_left = price "2.50" in
  let price_right = price "2.5" in
  Alcotest.(check string) "price canonical spelling" "2.5" (Hl_domain.Price.to_string price_left);
  Alcotest.(check int) "price ordering" 0 (Hl_domain.Price.compare price_left price_right);
  Alcotest.(check bool) "price numeric equality" true (Hl_domain.Price.equal price_left price_right);
  Alcotest.(check string) "price formatter" "2.5" (Format.asprintf "%a" Hl_domain.Price.pp price_left);
  let quantity_left = quantity "0.01250" in
  let quantity_right = quantity "0.0125" in
  Alcotest.(check string) "quantity canonical spelling" "0.0125" (Hl_domain.Quantity.to_string quantity_left);
  Alcotest.(check int) "quantity ordering" 0 (Hl_domain.Quantity.compare quantity_left quantity_right);
  Alcotest.(check bool) "quantity numeric equality" true (Hl_domain.Quantity.equal quantity_left quantity_right);
  Alcotest.(check string)
    "quantity formatter"
    "0.0125"
    (Format.asprintf "%a" Hl_domain.Quantity.pp quantity_left)
;;

let test_side_and_time_in_force_interfaces () =
  let module Side = Hl_domain.Side in
  List.iter
    (fun (word, expected) ->
       match Side.of_string word with
       | Ok actual ->
         Alcotest.(check string) "side spelling" word (Side.to_string actual);
         Alcotest.(check bool) "side equality reflexivity" true (Side.equal expected actual);
         Alcotest.(check string) "side formatter" word (Format.asprintf "%a" Side.pp actual)
       | Error _ -> Alcotest.fail ("valid side word rejected: " ^ word))
    [ "buy", Side.Buy; "sell", Side.Sell ];
  (match Side.of_string "BUY" with
   | Error Side.Invalid_word -> ()
   | _ -> Alcotest.fail "side parser accepted noncanonical capitalization");
  Alcotest.(check bool) "different sides are unequal" false (Side.equal Side.Buy Side.Sell);
  let module Tif = Hl_domain.Time_in_force in
  List.iter
    (fun (word, expected) ->
       match Tif.of_string word with
       | Ok actual ->
         Alcotest.(check string) "time-in-force spelling" word (Tif.to_string actual);
         Alcotest.(check bool) "time-in-force equality reflexivity" true (Tif.equal expected actual);
         Alcotest.(check string) "time-in-force formatter" word (Format.asprintf "%a" Tif.pp actual)
       | Error _ -> Alcotest.fail ("valid time-in-force rejected: " ^ word))
    [ "gtc", Tif.Gtc; "ioc", Tif.Ioc; "alo", Tif.Alo ];
  (match Tif.of_string "GTC" with
   | Error Tif.Invalid_word -> ()
   | _ -> Alcotest.fail "time-in-force parser accepted noncanonical capitalization");
  Alcotest.(check bool) "different time-in-force values are unequal" false (Tif.equal Tif.Gtc Tif.Ioc)
;;

let test_order_kind_and_position_effect_interfaces () =
  let module Kind = Hl_domain.Order_kind in
  let market_order = Kind.Market in
  let limit_order =
    Kind.Limit { price = price "10"; time_in_force = Hl_domain.Time_in_force.Ioc }
  in
  Alcotest.(check bool) "market order kind equality" true (Kind.equal market_order Kind.Market);
  Alcotest.(check bool) "different order kinds unequal" false (Kind.equal market_order limit_order);
  Alcotest.(check bool)
    "limit fields determine equality"
    true
    (Kind.equal
       limit_order
       (Kind.Limit { price = price "10.00"; time_in_force = Hl_domain.Time_in_force.Ioc }));
  Alcotest.(check string) "market order kind formatting" "market" (Format.asprintf "%a" Kind.pp market_order);
  Alcotest.(check string)
    "limit order kind formatting"
    "limit 10 ioc"
    (Format.asprintf "%a" Kind.pp limit_order);
  let module Effect = Hl_domain.Position_effect in
  Alcotest.(check bool)
    "same position effects are equal"
    true
    (Effect.equal Effect.May_open_or_close Effect.May_open_or_close);
  Alcotest.(check bool)
    "different position effects are unequal"
    false
    (Effect.equal Effect.May_open_or_close Effect.Reduce_only);
  Alcotest.(check string)
    "opening effect has no extra display suffix"
    ""
    (Format.asprintf "%a" Effect.pp Effect.May_open_or_close);
  Alcotest.(check string)
    "reduce-only effect display suffix"
    " reduce-only"
    (Format.asprintf "%a" Effect.pp Effect.Reduce_only)
;;

let test_order_interface () =
  let make ?(side = Hl_domain.Side.Buy) ?(quantity_text = "0.01") ?(effect = Hl_domain.Position_effect.May_open_or_close) () =
    Hl_domain.Order.create
      ~market:(market "BTC")
      ~side
      ~quantity:(quantity quantity_text)
      ~kind:Hl_domain.Order_kind.Market
      ~position_effect:effect
  in
  let order = make () in
  Alcotest.(check string) "order market observer" "BTC" (Hl_domain.Market.to_string (Hl_domain.Order.market order));
  Alcotest.(check bool) "order side observer" true (Hl_domain.Order.side order = Hl_domain.Side.Buy);
  Alcotest.(check string)
    "order quantity observer"
    "0.01"
    (Hl_domain.Quantity.to_string (Hl_domain.Order.quantity order));
  Alcotest.(check bool)
    "order kind observer"
    true
    (Hl_domain.Order.kind order = Hl_domain.Order_kind.Market);
  Alcotest.(check bool)
    "order effect observer"
    true
    (Hl_domain.Order.position_effect order = Hl_domain.Position_effect.May_open_or_close);
  Alcotest.(check bool) "equal complete orders" true (Hl_domain.Order.equal order (make ~quantity_text:"0.0100" ()));
  Alcotest.(check bool) "side participates in order equality" false (Hl_domain.Order.equal order (make ~side:Hl_domain.Side.Sell ()));
  Alcotest.(check bool)
    "position effect participates in order equality"
    false
    (Hl_domain.Order.equal order (make ~effect:Hl_domain.Position_effect.Reduce_only ()))
;;

let test_pair_quote_interface () =
  let module Quote = Hl_domain.Pair_quote in
  let quote =
    match Quote.create ~market:(market "BTC") ~mid:(price "30000") ~size_decimals:3 with
    | Ok quote -> quote
    | Error _ -> Alcotest.fail "valid pair quote was rejected"
  in
  Alcotest.(check string) "quote market observer" "BTC" (Hl_domain.Market.to_string (Quote.market quote));
  Alcotest.(check string) "quote mid observer" "30000" (Hl_domain.Price.to_string (Quote.mid quote));
  Alcotest.(check int) "quote size precision observer" 3 (Quote.size_decimals quote);
  Alcotest.(check bool)
    "quote equality"
    true
    (Quote.equal quote (match Quote.create ~market:(market "BTC") ~mid:(price "30000.0") ~size_decimals:3 with Ok v -> v | Error _ -> Alcotest.fail "valid quote rejected"));
  List.iter
    (fun size_decimals ->
       match Quote.create ~market:(market "BTC") ~mid:(price "1") ~size_decimals with
       | Error Quote.Invalid_size_precision -> ()
       | Ok _ -> Alcotest.fail "invalid size precision was accepted")
    [ -1; 7 ]
;;

let test_wallet_interface () =
  let module Wallet = Hl_domain.Wallet in
  let address = "0xABCDEFabcdefABCDEFabcdefABCDEFabcdefABCD" in
  let parsed = wallet address in
  Alcotest.(check string)
    "wallet address is normalized"
    "0xabcdefabcdefabcdefabcdefabcdefabcdefabcd"
    (Wallet.to_string parsed);
  Alcotest.(check bool)
    "normalized addresses compare equal"
    true
    (Wallet.equal parsed (wallet (String.lowercase_ascii address)));
  (match Wallet.of_string "0x123" with
   | Error Wallet.Invalid_length -> ()
   | _ -> Alcotest.fail "wrong wallet length was accepted");
  (match Wallet.of_string ("0X" ^ String.make 40 '1') with
   | Error Wallet.Invalid_prefix -> ()
   | _ -> Alcotest.fail "wrong wallet prefix was accepted");
  (match Wallet.of_string ("0x" ^ String.make 39 '1' ^ "g") with
   | Error Wallet.Invalid_hex -> ()
   | _ -> Alcotest.fail "non-hex wallet character was accepted")
;;

let test_account_summary_interface () =
  let module Summary = Hl_domain.Account_summary in
  let account_wallet = wallet ("0x" ^ String.make 40 '2') in
  let position =
    Summary.position ~market:(market "BTC") ~size:(decimal "-0.012") ~entry_price:(Some (price "30000"))
  in
  Alcotest.(check string) "position market observer" "BTC" (Hl_domain.Market.to_string (Summary.market position));
  Alcotest.(check string) "signed position size observer" "-0.012" (Hl_domain.Decimal.to_string (Summary.size position));
  Alcotest.(check bool)
    "optional entry-price observer"
    true
    (Summary.entry_price position = Some (price "30000.0"));
  let account = Summary.create ~wallet:account_wallet ~positions:[ position ] in
  Alcotest.(check string)
    "account wallet observer"
    (Hl_domain.Wallet.to_string account_wallet)
    (Hl_domain.Wallet.to_string (Summary.wallet account));
  Alcotest.(check int) "account positions observer" 1 (List.length (Summary.positions account));
  Alcotest.(check bool)
    "account summary equality"
    true
    (Summary.equal
       account
       (Summary.create
          ~wallet:account_wallet
          ~positions:
            [ Summary.position
                ~market:(market "BTC")
                ~size:(decimal "-0.0120")
                ~entry_price:(Some (price "30000.00"))
            ]));
  Alcotest.(check bool)
    "account positions are part of equality"
    false
    (Summary.equal account (Summary.create ~wallet:account_wallet ~positions:[]));
  Alcotest.(check bool)
    "no entry price differs from a known entry price"
    false
    (Summary.equal
       (Summary.create
          ~wallet:account_wallet
          ~positions:[ Summary.position ~market:(market "BTC") ~size:(decimal "1") ~entry_price:None ])
       (Summary.create
          ~wallet:account_wallet
          ~positions:[ Summary.position ~market:(market "BTC") ~size:(decimal "1") ~entry_price:(Some (price "1")) ]))
;;

let test_wallet_summary_interface () =
  let module Summary = Hl_domain.Wallet_summary in
  let account_wallet = wallet ("0x" ^ String.make 40 '3') in
  let balance =
    match Summary.balance ~token:"USDC" ~total:(decimal "10") ~hold:(decimal "2") with
    | Ok balance -> balance
    | Error _ -> Alcotest.fail "valid balance was rejected"
  in
  Alcotest.(check string) "token observer" "USDC" (Summary.token balance);
  Alcotest.(check string) "total observer" "10" (Hl_domain.Decimal.to_string (Summary.total balance));
  Alcotest.(check string) "hold observer" "2" (Hl_domain.Decimal.to_string (Summary.hold balance));
  (match Summary.balance ~token:"USDC" ~total:(decimal "-1") ~hold:(decimal "0") with
   | Error Summary.Negative_balance -> ()
   | _ -> Alcotest.fail "negative balance was not rejected");
  (match Summary.balance ~token:"USDC" ~total:(decimal "1") ~hold:(decimal "2") with
   | Error Summary.Hold_exceeds_total -> ()
   | _ -> Alcotest.fail "hold above total was not rejected");
  let summary = Summary.create ~wallet:account_wallet ~balances:[ balance ] in
  Alcotest.(check string)
    "summary wallet observer"
    (Hl_domain.Wallet.to_string account_wallet)
    (Hl_domain.Wallet.to_string (Summary.wallet summary));
  Alcotest.(check int) "summary balances observer" 1 (List.length (Summary.balances summary));
  Alcotest.(check bool)
    "summary equality"
    true
    (Summary.equal
       summary
       (Summary.create
          ~wallet:account_wallet
          ~balances:
            [ (match Summary.balance ~token:"USDC" ~total:(decimal "10.0") ~hold:(decimal "2.00") with
               | Ok item -> item
               | Error _ -> Alcotest.fail "equivalent balance rejected") ]));
  Alcotest.(check bool)
    "balance ordering contributes to equality"
    false
    (Summary.equal summary (Summary.create ~wallet:account_wallet ~balances:[]))
;;

let tests =
  [ "decimal", [ Alcotest.test_case "public algebra and parsing laws" `Quick test_decimal_interface ]
  ; "market", [ Alcotest.test_case "public validation and observers" `Quick test_market_interface ]
  ; "price_quantity", [ Alcotest.test_case "public parsing and observer interfaces" `Quick test_price_and_quantity_interfaces ]
  ; "side_time_in_force", [ Alcotest.test_case "public enum interfaces" `Quick test_side_and_time_in_force_interfaces ]
  ; "order_kind_position_effect", [ Alcotest.test_case "public value interfaces" `Quick test_order_kind_and_position_effect_interfaces ]
  ; "order", [ Alcotest.test_case "public construction, observer, and equality interface" `Quick test_order_interface ]
  ; "pair_quote", [ Alcotest.test_case "public construction and observer interface" `Quick test_pair_quote_interface ]
  ; "wallet", [ Alcotest.test_case "public address validation interface" `Quick test_wallet_interface ]
  ; "account_summary", [ Alcotest.test_case "public position and summary interface" `Quick test_account_summary_interface ]
  ; "wallet_summary", [ Alcotest.test_case "public balance and summary interface" `Quick test_wallet_summary_interface ]
  ]
;;
