let hex_of_bytes bytes =
  let alphabet = "0123456789abcdef" in
  let output = Bytes.create (Bytes.length bytes * 2) in
  for index = 0 to Bytes.length bytes - 1 do
    let byte = Char.code (Bytes.get bytes index) in
    Bytes.set output (index * 2) alphabet.[byte lsr 4];
    Bytes.set output ((index * 2) + 1) alphabet.[byte land 0x0f]
  done;
  Bytes.to_string output
;;

let bytes_of_hex value =
  let value =
    if String.length value >= 2 && String.sub value 0 2 = "0x"
    then String.sub value 2 (String.length value - 2)
    else value
  in
  if String.length value mod 2 <> 0 then invalid_arg "hex string has an odd length";
  let digit = function
    | '0' .. '9' as value -> Char.code value - Char.code '0'
    | 'a' .. 'f' as value -> Char.code value - Char.code 'a' + 10
    | 'A' .. 'F' as value -> Char.code value - Char.code 'A' + 10
    | _ -> invalid_arg "hex string contains a non-hexadecimal digit"
  in
  Bytes.init
    (String.length value / 2)
    (fun index ->
       Char.chr ((digit value.[index * 2] lsl 4) lor digit value.[(index * 2) + 1]))
;;

let check_bytes label expected actual =
  Alcotest.(check string) label expected (hex_of_bytes actual)
;;

let test_keccak256_public_interface () =
  let vectors =
    [ "empty", Bytes.empty, "c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
    ; "one byte", Bytes.of_string "x", "7521d1cadbcfa91eec65aa16715b94ffc1c9654ba57ea2ef1a2127bca1127a83"
    ; "EIP-712 string", Bytes.of_string "Hyperliquid", "c4c011c98d34baa54c199400ed4c43a23cc68aa1e648ad02040328cdb053d6c4"
    ; "31 bytes", Bytes.make 31 'x', "69b1c55ed2771e664c5c977ea2f4ed8f07bc883b6f3593f5f379a200176305cf"
    ; "32 bytes", Bytes.make 32 'x', "5601c4475f2f6aa73d6a70a56f9c756f24d211a914cc7aff3fb80d2d8741c868"
    ; "135 byte rate boundary", Bytes.make 135 'x', "16570bdb055e663ea1cb57ac6f09194f4bc7b7070847971fc0b86710366dc34f"
    ; "136 byte rate boundary", Bytes.make 136 'x', "50da8ef3747b7a7f01d08563aa11c72a2a668563fb928adc6e8d2a1ab4e36096"
    ; "137 byte rate boundary", Bytes.make 137 'x', "01e0852c139fa337a5d3f746ab3b2d3400442195225e2f10c34702f8f37ae8d3"
    ; "two complete rate blocks", Bytes.make 272 'x', "96bc2208643ac0c338f0aee0c5fce6b05e3deab879d939a413e8094ab5895377"
    ; "varied multi-block bytes", Bytes.init 160 Char.chr, "b09d02588b984210a0c37dbc240112b14b62c472aeca91f747323f2f71104c8c"
    ]
  in
  List.iter
    (fun (name, input, expected) ->
       check_bytes
         (name ^ " OCaml Keccak golden vector")
         expected
         (Hl_hyperliquid.Keccak256.digest_bytes input);
       check_bytes
         (name ^ " OpenSSL KECCAK-256 golden vector")
         expected
         (Openssl_reference.keccak256 input))
    vectors;
  Alcotest.(check string)
    "string convenience function uses Ethereum Keccak"
    "7521d1cadbcfa91eec65aa16715b94ffc1c9654ba57ea2ef1a2127bca1127a83"
    (Hl_hyperliquid.Keccak256.digest "x" |> Bytes.of_string |> hex_of_bytes);
  Alcotest.(check bool)
    "Ethereum Keccak differs from FIPS SHA3-256"
    true
    (not
       (String.equal
          (Hl_hyperliquid.Keccak256.digest_bytes Bytes.empty |> hex_of_bytes)
          "a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a"))
;;

let test_secp256k1_public_interface () =
  let private_key = Bytes.make 32 '\x11' in
  let expected_public_key =
    bytes_of_hex
      "044f355bdcb7cc0af728ef3cceb9615d90684bb5b2ca5f859ab0f0b704075871aa385b6b1b8ead809ca67454d9683fcf2ba03456d6fe2c4abe2b07f0fbdbb2f1c1"
  in
  let public_key =
    match Hl_hyperliquid.Secp256k1.public_key ~private_key with
    | Ok value -> value
    | Error error -> Alcotest.fail (Hl_hyperliquid.Secp256k1.error_to_string error)
  in
  let openssl_public_key = Openssl_reference.secp256k1_public_key private_key in
  check_bytes "libsecp256k1 public key matches SDK golden vector" (hex_of_bytes expected_public_key) public_key;
  check_bytes "OpenSSL public key matches SDK golden vector" (hex_of_bytes expected_public_key) openssl_public_key;
  check_bytes "independent public-key implementations agree" (hex_of_bytes public_key) openssl_public_key;
  let digest =
    bytes_of_hex "55b2b4c721a8da332daea4141de562f501e8a43650745af400813551ca0a1b25"
  in
  let expected_r =
    "0xc3217d5b97eaf7c2c56a4a25903dab2d7d40e72ad73b6c464d2ce4203fcc3b23"
  in
  let expected_s =
    "0x5aff25d48e17382e1951ba845e82f9393cb22f169af7a704a0a1eb4297cbae93"
  in
  let signature =
    match Hl_hyperliquid.Secp256k1.sign ~private_key ~digest with
    | Ok value -> value
    | Error error -> Alcotest.fail (Hl_hyperliquid.Secp256k1.error_to_string error)
  in
  Alcotest.(check string) "SDK golden r component" expected_r (Hl_hyperliquid.Secp256k1.r signature);
  Alcotest.(check string) "SDK golden s component" expected_s (Hl_hyperliquid.Secp256k1.s signature);
  Alcotest.(check int) "Ethereum recovery id" 28 (Hl_hyperliquid.Secp256k1.v signature);
  let recovered =
    match Hl_hyperliquid.Secp256k1.recover_public_key ~digest signature with
    | Ok value -> value
    | Error error -> Alcotest.fail (Hl_hyperliquid.Secp256k1.error_to_string error)
  in
  check_bytes "recoverable signature returns signer public key" (hex_of_bytes expected_public_key) recovered;
  Alcotest.(check bool)
    "OpenSSL independently validates the SDK signature"
    true
    (Openssl_reference.verify_secp256k1
       ~public_key:expected_public_key
       ~digest
       ~r:(bytes_of_hex expected_r)
       ~s:(bytes_of_hex expected_s));
  let changed_digest = Bytes.copy digest in
  Bytes.set changed_digest 0 (Char.chr (Char.code (Bytes.get changed_digest 0) lxor 1));
  Alcotest.(check bool)
    "OpenSSL rejects a changed message digest"
    false
    (Openssl_reference.verify_secp256k1
       ~public_key:expected_public_key
       ~digest:changed_digest
       ~r:(bytes_of_hex expected_r)
       ~s:(bytes_of_hex expected_s));
  (match Hl_hyperliquid.Secp256k1.public_key ~private_key:(Bytes.make 31 '\001') with
   | Error Hl_hyperliquid.Secp256k1.Invalid_private_key -> ()
   | _ -> Alcotest.fail "short private key was not rejected");
  (match Hl_hyperliquid.Secp256k1.public_key ~private_key:(Bytes.make 32 '\000') with
   | Error Hl_hyperliquid.Secp256k1.Invalid_private_key -> ()
   | _ -> Alcotest.fail "zero private scalar was not rejected");
  (match
     Hl_hyperliquid.Secp256k1.sign
       ~private_key
       ~digest:(Bytes.make 31 '\000')
   with
   | Error Hl_hyperliquid.Secp256k1.Invalid_digest -> ()
   | _ -> Alcotest.fail "short digest was not rejected");
  (match Hl_hyperliquid.Secp256k1.sign ~private_key:(Bytes.make 32 '\000') ~digest with
   | Error Hl_hyperliquid.Secp256k1.Invalid_private_key -> ()
   | _ -> Alcotest.fail "invalid signing scalar was not rejected");
  (match Hl_hyperliquid.Secp256k1.recover_public_key ~digest:(Bytes.make 31 '\000') signature with
   | Error Hl_hyperliquid.Secp256k1.Invalid_digest -> ()
   | _ -> Alcotest.fail "short recovery digest was not rejected");
  List.iter
    (fun error ->
       Alcotest.(check bool)
         "secp256k1 error has a diagnostic"
         true
         (String.length (Hl_hyperliquid.Secp256k1.error_to_string error) > 0))
    [ Hl_hyperliquid.Secp256k1.Invalid_private_key
    ; Hl_hyperliquid.Secp256k1.Invalid_digest
    ; Hl_hyperliquid.Secp256k1.Invalid_signature
    ; Hl_hyperliquid.Secp256k1.Unsupported_recovery_id 2
    ; Hl_hyperliquid.Secp256k1.Backend_unavailable "fixture"
    ]
;;

let test_ethereum_key_public_interface () =
  let key_hex = "0x" ^ String.make 64 '1' in
  let key =
    match Hl_hyperliquid.Ethereum_key.of_private_key_hex key_hex with
    | Ok value -> value
    | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error)
  in
  let identity = Hl_hyperliquid.Ethereum_key.identity key in
  Alcotest.(check string)
    "derived EVM address"
    "0x19e7e376e7c213b7e7e7e46cc70a5dd086daff2a"
    (Hl_domain.Wallet.to_string identity.address);
  Alcotest.(check string)
    "derived full uncompressed public key"
    "0x044f355bdcb7cc0af728ef3cceb9615d90684bb5b2ca5f859ab0f0b704075871aa385b6b1b8ead809ca67454d9683fcf2ba03456d6fe2c4abe2b07f0fbdbb2f1c1"
    identity.public_key;
  let uppercase_address = "0x" ^ String.uppercase_ascii (String.sub (Hl_domain.Wallet.to_string identity.address) 2 40) in
  let uppercase_public_key = "0x" ^ String.uppercase_ascii (String.sub identity.public_key 2 130) in
  (match
     Hl_hyperliquid.Ethereum_key.matches
       key
       ~expected_address:uppercase_address
       ~expected_public_key:uppercase_public_key
   with
   | Ok () -> ()
   | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error));
  (match Hl_hyperliquid.Ethereum_key.matches key ~expected_address:"bad" ~expected_public_key:identity.public_key with
   | Error Hl_hyperliquid.Ethereum_key.Invalid_expected_address -> ()
   | _ -> Alcotest.fail "malformed expected address was not rejected");
  (match Hl_hyperliquid.Ethereum_key.matches key ~expected_address:(Hl_domain.Wallet.to_string identity.address) ~expected_public_key:"0x04" with
   | Error Hl_hyperliquid.Ethereum_key.Invalid_expected_public_key -> ()
   | _ -> Alcotest.fail "malformed expected public key was not rejected");
  (match
     Hl_hyperliquid.Ethereum_key.matches
       key
       ~expected_address:"0x0000000000000000000000000000000000000001"
       ~expected_public_key:identity.public_key
   with
   | Error (Hl_hyperliquid.Ethereum_key.Identity_mismatch _) -> ()
   | _ -> Alcotest.fail "mismatched address was not rejected");
  (match
     Hl_hyperliquid.Ethereum_key.matches
       key
       ~expected_address:(Hl_domain.Wallet.to_string identity.address)
       ~expected_public_key:(identity.public_key ^ "00")
   with
   | Error Hl_hyperliquid.Ethereum_key.Invalid_expected_public_key -> ()
   | _ -> Alcotest.fail "wrong public-key length was not rejected");
  (match Hl_hyperliquid.Ethereum_key.of_private_key_hex "0x1234" with
   | Error Hl_hyperliquid.Ethereum_key.Invalid_private_key_format -> ()
   | _ -> Alcotest.fail "short hexadecimal private key was not rejected");
  (match Hl_hyperliquid.Ethereum_key.of_private_key_hex ("0x" ^ String.make 64 '0') with
   | Error Hl_hyperliquid.Ethereum_key.Invalid_private_key_scalar -> ()
   | _ -> Alcotest.fail "zero private-key scalar was not rejected");
  (match Hl_hyperliquid.Ethereum_key.of_private_key_hex (String.make 64 '1') with
   | Ok _ -> ()
   | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error));
  let digest = bytes_of_hex "55b2b4c721a8da332daea4141de562f501e8a43650745af400813551ca0a1b25" in
  (match Hl_hyperliquid.Ethereum_key.sign_digest key digest with
   | Ok signature ->
     Alcotest.(check string)
       "Ethereum_key sign_digest r"
       "0xc3217d5b97eaf7c2c56a4a25903dab2d7d40e72ad73b6c464d2ce4203fcc3b23"
       (Hl_hyperliquid.Signature.r signature)
   | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error));
  (match Hl_hyperliquid.Ethereum_key.sign_digest key (Bytes.make 31 '\000') with
   | Error (Hl_hyperliquid.Ethereum_key.Signing_failure _) -> ()
   | _ -> Alcotest.fail "invalid digest did not produce a signing failure");
  (match Hl_hyperliquid.Ethereum_key.self_test key with
   | Ok () -> ()
   | Error error -> Alcotest.fail (Hl_hyperliquid.Ethereum_key.error_to_string error));
  List.iter
    (fun error ->
       Alcotest.(check bool)
         "Ethereum key error has a diagnostic"
         true
         (String.length (Hl_hyperliquid.Ethereum_key.error_to_string error) > 0))
    [ Hl_hyperliquid.Ethereum_key.Invalid_private_key_format
    ; Hl_hyperliquid.Ethereum_key.Invalid_private_key_scalar
    ; Hl_hyperliquid.Ethereum_key.Invalid_expected_address
    ; Hl_hyperliquid.Ethereum_key.Invalid_expected_public_key
    ; Hl_hyperliquid.Ethereum_key.Identity_mismatch "fixture"
    ; Hl_hyperliquid.Ethereum_key.Signing_failure "fixture"
    ]
;;

let test_signature_public_interface () =
  let expected_r = "0xc3217d5b97eaf7c2c56a4a25903dab2d7d40e72ad73b6c464d2ce4203fcc3b23" in
  let expected_s = "0x5aff25d48e17382e1951ba845e82f9393cb22f169af7a704a0a1eb4297cbae93" in
  let signature =
    match Hl_hyperliquid.Signature.create ~r:expected_r ~s:expected_s ~v:28 with
    | Ok value -> value
    | Error _ -> Alcotest.fail "valid SDK signature was rejected"
  in
  Alcotest.(check string) "r observer" expected_r (Hl_hyperliquid.Signature.r signature);
  Alcotest.(check string) "s observer" expected_s (Hl_hyperliquid.Signature.s signature);
  Alcotest.(check int) "v observer" 28 (Hl_hyperliquid.Signature.v signature);
  Alcotest.(check bool)
    "signature JSON shape"
    true
    (Hl_hyperliquid.Signature.to_json signature
     = `Assoc [ "r", `String expected_r; "s", `String expected_s; "v", `Int 28 ]);
  List.iter
    (fun r ->
       match Hl_hyperliquid.Signature.create ~r ~s:expected_s ~v:27 with
       | Error Hl_hyperliquid.Signature.Invalid_r -> ()
       | _ -> Alcotest.fail ("invalid r accepted: " ^ r))
    [ ""; "12"; "0xz1"; "0x" ^ String.make 65 '1' ];
  List.iter
    (fun s ->
       match Hl_hyperliquid.Signature.create ~r:expected_r ~s ~v:27 with
       | Error Hl_hyperliquid.Signature.Invalid_s -> ()
       | _ -> Alcotest.fail ("invalid s accepted: " ^ s))
    [ ""; "12"; "0xGG"; "0x" ^ String.make 65 '1' ];
  List.iter
    (fun v ->
       match Hl_hyperliquid.Signature.create ~r:expected_r ~s:expected_s ~v with
       | Error Hl_hyperliquid.Signature.Invalid_v -> ()
       | _ -> Alcotest.fail ("invalid recovery value accepted: " ^ string_of_int v))
    [ 0; 1; 26; 29; 255 ]
;;

let expect_typed_value label field value expected =
  match Hl_hyperliquid.Typed_data.encode_value field value with
  | Ok actual -> check_bytes label expected actual
  | Error error -> Alcotest.fail (Hl_hyperliquid.Typed_data.error_to_string error)
;;

let test_typed_data_public_interface () =
  let module Typed = Hl_hyperliquid.Typed_data in
  let fields =
    [ { Typed.name = "name"; kind = Typed.String }
    ; { name = "owner"; kind = Typed.Address }
    ; { name = "active"; kind = Typed.Boolean }
    ; { name = "count"; kind = Typed.Uint64 }
    ; { name = "chainId"; kind = Typed.Uint256 }
    ; { name = "salt"; kind = Typed.Bytes32 }
    ]
  in
  Alcotest.(check string)
    "all EIP-712 field kinds have canonical type text"
    "T(string name,address owner,bool active,uint64 count,uint256 chainId,bytes32 salt)"
    (Typed.encode_type "T" fields);
  expect_typed_value
    "string encodes to its Ethereum Keccak"
    (List.nth fields 0)
    (`String "Hyperliquid")
    "c4c011c98d34baa54c199400ed4c43a23cc68aa1e648ad02040328cdb053d6c4";
  expect_typed_value
    "address is left-padded to one ABI word"
    (List.nth fields 1)
    (`String "0x1111111111111111111111111111111111111111")
    (String.make 24 '0' ^ String.make 40 '1');
  expect_typed_value
    "boolean true is ABI encoded"
    (List.nth fields 2)
    (`Bool true)
    (String.make 63 '0' ^ "1");
  expect_typed_value
    "uint64 is encoded as one ABI word"
    (List.nth fields 3)
    (`Int 42)
    (String.make 62 '0' ^ "2a");
  expect_typed_value
    "uint256 is encoded as one ABI word"
    (List.nth fields 4)
    (`Int 1337)
    (String.make 60 '0' ^ "0539");
  expect_typed_value
    "bytes32 preserves all bytes"
    (List.nth fields 5)
    (`String ("0x" ^ String.make 64 'a'))
    (String.make 64 'a');
  let invalid_values =
    [ List.nth fields 0, `Int 1
    ; List.nth fields 1, `String "0x1234"
    ; List.nth fields 2, `String "true"
    ; List.nth fields 3, `Intlit "18446744073709551616"
    ; List.nth fields 4, `Intlit "-1"
    ; List.nth fields 5, `String "0xab"
    ]
  in
  List.iter
    (fun (field, value) ->
       match Typed.encode_value field value with
       | Error (Typed.Invalid_field name) when name = field.name -> ()
       | _ -> Alcotest.fail ("invalid EIP-712 field was accepted: " ^ field.name))
    invalid_values;
  (match
     Typed.struct_hash
       ~type_name:"Example"
       [ List.hd fields ]
       (`Assoc [])
   with
   | Error (Typed.Missing_field "name") -> ()
   | _ -> Alcotest.fail "missing EIP-712 field was not reported");
  let message =
    `Assoc
      [ "source", `String "b"
      ; ( "connectionId"
        , `String "0x61d3cdc9633fadd8b18a9e08fa5c19b457674645cadc9c32747ab121d5a22601" )
      ]
  in
  let connection_fields =
    [ { Typed.name = "source"; kind = Typed.String }
    ; { name = "connectionId"; kind = Typed.Bytes32 }
    ]
  in
  (match Typed.struct_hash ~type_name:"Agent" connection_fields message with
   | Ok hash ->
     Alcotest.(check string)
       "SDK Agent struct hash"
       "c7544ae122c9e5a564c2a19fd8504e5f491548f76231882431af1554379d9da8"
       (hex_of_bytes hash)
   | Error error -> Alcotest.fail (Typed.error_to_string error));
  (match
     Typed.digest
       ~domain_name:"Exchange"
       ~chain_id:(Z.of_int 1337)
       ~primary_type:"Agent"
       ~fields:connection_fields
       ~message
   with
   | Ok digest ->
     Alcotest.(check string)
       "official SDK EIP-712 signing digest"
       "55b2b4c721a8da332daea4141de562f501e8a43650745af400813551ca0a1b25"
       (hex_of_bytes digest)
   | Error error -> Alcotest.fail (Typed.error_to_string error));
  (match
     Typed.digest
       ~domain_name:"Exchange"
       ~chain_id:(Z.of_int (-1))
       ~primary_type:"Agent"
       ~fields:connection_fields
       ~message
   with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "negative EIP-712 chain id was accepted");
  List.iter
    (fun error ->
       Alcotest.(check bool)
         "typed-data error has a diagnostic"
         true
         (String.length (Typed.error_to_string error) > 0))
    [ Typed.Missing_field "fixture"; Typed.Invalid_field "fixture"; Typed.Invalid_domain ]
;;

let msgpack_hex value =
  match Hl_hyperliquid.Msgpack.encode value with
  | Ok encoded -> hex_of_bytes encoded
  | Error error -> Alcotest.fail (Hl_hyperliquid.Msgpack.error_to_string error)
;;

let test_msgpack_public_interface () =
  let exact_vectors =
    [ "nil", `Null, "c0"
    ; "false", `Bool false, "c2"
    ; "true", `Bool true, "c3"
    ; "negative fixint minimum", `Int (-32), "e0"
    ; "negative int8 boundary", `Int (-33), "d0df"
    ; "positive fixint maximum", `Int 127, "7f"
    ; "positive uint8 boundary", `Int 128, "cc80"
    ; "positive uint16 boundary", `Int 256, "cd0100"
    ; "float64", `Float 1.5, "cb3ff8000000000000"
    ; "string", `String "a", "a161"
    ; "array", `List [ `Int 1; `Bool true ], "9201c3"
    ; "ordered map", `Assoc [ "b", `Int 1; "a", `Int 2 ], "82a16201a16102"
    ]
  in
  List.iter
    (fun (name, value, expected) ->
       Alcotest.(check string) (name ^ " MessagePack golden bytes") expected (msgpack_hex value))
    exact_vectors;
  Alcotest.(check string)
    "str8 length boundary"
    ("d920" ^ String.init 64 (fun index -> if index mod 2 = 0 then '7' else '8'))
    (msgpack_hex (`String (String.make 32 'x')));
  Alcotest.(check string)
    "array16 length boundary"
    "dc0010"
    (String.sub (msgpack_hex (`List (List.init 16 (fun _ -> `Null)))) 0 6);
  (match Hl_hyperliquid.Msgpack.encode (`Float nan) with
   | Error (Hl_hyperliquid.Msgpack.Unsupported_value "non-finite float") -> ()
   | _ -> Alcotest.fail "non-finite float was not rejected");
  List.iter
    (fun integer ->
       match Hl_hyperliquid.Msgpack.encode (`Intlit integer) with
       | Error Hl_hyperliquid.Msgpack.Integer_out_of_range -> ()
       | _ -> Alcotest.fail ("out-of-range MessagePack integer accepted: " ^ integer))
    [ "18446744073709551616"; "-9223372036854775809" ];
  (match Hl_hyperliquid.Msgpack.encode (`Intlit "not-an-integer") with
   | Error (Hl_hyperliquid.Msgpack.Unsupported_value "invalid integer literal") -> ()
   | _ -> Alcotest.fail "malformed integer literal was not rejected");
  List.iter
    (fun error ->
       Alcotest.(check bool)
         "MessagePack error has a diagnostic"
         true
         (String.length (Hl_hyperliquid.Msgpack.error_to_string error) > 0))
    [ Hl_hyperliquid.Msgpack.Unsupported_value "fixture"
    ; Hl_hyperliquid.Msgpack.Integer_out_of_range
    ]
;;

let test_hyperliquid_signing_public_interface () =
  let action = `Assoc [ "type", `String "noop" ] in
  (match
     Hl_hyperliquid.Hyperliquid_signing.action_hash
       ~nonce:1_700_000_000_000L
       ~vault_address:None
       ~expires_after:None
       action
   with
   | Ok hash ->
     Alcotest.(check int) "action hash width" 32 (Bytes.length hash)
   | Error error -> Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error));
  let l1_action = `Assoc [ "type", `String "order"; "payload", `String "test" ] in
  (match
     Hl_hyperliquid.Hyperliquid_signing.digest
       ~network:Hl_hyperliquid.Network.Testnet
       ~nonce:1_700_000_000_000L
       ~vault_address:None
       ~expires_after:None
       ~action:l1_action
   with
   | Ok digest ->
     Alcotest.(check int) "L1 digest width" 32 (Bytes.length digest)
   | Error error -> Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error));
  (match
     Hl_hyperliquid.Hyperliquid_signing.digest
       ~network:Hl_hyperliquid.Network.Mainnet
       ~nonce:1_700_000_000_000L
       ~vault_address:None
       ~expires_after:None
       ~action:l1_action
   with
   | Ok digest ->
     Alcotest.(check bool)
       "mainnet and testnet L1 signing domains differ"
       true
       (not
          (Bytes.equal
             digest
             (match
                Hl_hyperliquid.Hyperliquid_signing.digest
                  ~network:Hl_hyperliquid.Network.Testnet
                  ~nonce:1_700_000_000_000L
                  ~vault_address:None
                  ~expires_after:None
                  ~action:l1_action
              with
              | Ok value -> value
              | Error error -> Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error))))
   | Error error -> Alcotest.fail (Hl_hyperliquid.Hyperliquid_signing.error_to_string error));
  let invalid_cases =
    [ ( "negative nonce"
      , Hl_hyperliquid.Hyperliquid_signing.digest
          ~network:Hl_hyperliquid.Network.Testnet
          ~nonce:(-1L)
          ~vault_address:None
          ~expires_after:None
          ~action:l1_action
      , Hl_hyperliquid.Hyperliquid_signing.Invalid_nonce )
    ; ( "invalid vault address"
      , Hl_hyperliquid.Hyperliquid_signing.action_hash
          ~nonce:1L
          ~vault_address:(Some "bad")
          ~expires_after:None
          action
      , Hl_hyperliquid.Hyperliquid_signing.Invalid_vault_address )
    ; ( "negative expiration"
      , Hl_hyperliquid.Hyperliquid_signing.action_hash
          ~nonce:1L
          ~vault_address:None
          ~expires_after:(Some (-1L))
          action
      , Hl_hyperliquid.Hyperliquid_signing.Invalid_expiration )
    ]
  in
  List.iter
    (fun (name, result, expected) ->
       match result with
       | Error actual when actual = expected -> ()
       | _ -> Alcotest.fail (name ^ " was not rejected with the expected error"))
    invalid_cases;
  (match
     Hl_hyperliquid.Hyperliquid_signing.digest
       ~network:Hl_hyperliquid.Network.Testnet
       ~nonce:1L
       ~vault_address:None
       ~expires_after:None
       ~action:(`String "not-an-action")
   with
   | Error (Hl_hyperliquid.Hyperliquid_signing.Invalid_action _) -> ()
   | _ -> Alcotest.fail "non-object action was not rejected");
  let invalid_messagepack =
    `Assoc [ "type", `String "order"; "payload", `Float nan ]
  in
  (match
     Hl_hyperliquid.Hyperliquid_signing.action_hash
       ~nonce:1L
       ~vault_address:None
       ~expires_after:None
       invalid_messagepack
   with
   | Error (Hl_hyperliquid.Hyperliquid_signing.Messagepack_failure _) -> ()
   | _ -> Alcotest.fail "MessagePack failure was not lifted through signing API");
  List.iter
    (fun error ->
       Alcotest.(check bool)
         "Hyperliquid signing error has a diagnostic"
         true
         (String.length (Hl_hyperliquid.Hyperliquid_signing.error_to_string error) > 0))
    [ Hl_hyperliquid.Hyperliquid_signing.Invalid_action "fixture"
    ; Hl_hyperliquid.Hyperliquid_signing.Invalid_nonce
    ; Hl_hyperliquid.Hyperliquid_signing.Invalid_vault_address
    ; Hl_hyperliquid.Hyperliquid_signing.Invalid_expiration
    ; Hl_hyperliquid.Hyperliquid_signing.Messagepack_failure "fixture"
    ; Hl_hyperliquid.Hyperliquid_signing.Typed_data_failure "fixture"
    ]
;;

let tests =
  [ "keccak256", [ Alcotest.test_case "public interface vectors and OpenSSL parity" `Quick test_keccak256_public_interface ]
  ; "secp256k1", [ Alcotest.test_case "public interface vectors and OpenSSL parity" `Quick test_secp256k1_public_interface ]
  ; "ethereum_key", [ Alcotest.test_case "public interface validation" `Quick test_ethereum_key_public_interface ]
  ; "signature", [ Alcotest.test_case "public interface validation and JSON" `Quick test_signature_public_interface ]
  ; "typed_data", [ Alcotest.test_case "public interface field and digest vectors" `Quick test_typed_data_public_interface ]
  ; "msgpack", [ Alcotest.test_case "public interface markers and failures" `Quick test_msgpack_public_interface ]
  ; "hyperliquid_signing", [ Alcotest.test_case "public interface validation" `Quick test_hyperliquid_signing_public_interface ]
  ]
;;
