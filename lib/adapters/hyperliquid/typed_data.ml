type field_kind =
  | String
  | Address
  | Boolean
  | Uint64
  | Uint256
  | Bytes32

type field =
  { name : string
  ; kind : field_kind
  }

type error =
  | Missing_field of string
  | Invalid_field of string
  | Invalid_domain

let error_to_string = function
  | Missing_field name -> "missing EIP-712 field " ^ name
  | Invalid_field name -> "invalid EIP-712 field " ^ name
  | Invalid_domain -> "invalid EIP-712 domain"
;;

let type_name_of_kind = function
  | String -> "string"
  | Address -> "address"
  | Boolean -> "bool"
  | Uint64 -> "uint64"
  | Uint256 -> "uint256"
  | Bytes32 -> "bytes32"
;;

let word_of_z value =
  match Z.sign value < 0 || Z.numbits value > 256 with
  | true -> Error Invalid_domain
  | false ->
    Ok
      (Bytes.init 32 (fun index ->
         Z.extract value ((31 - index) * 8) 8 |> Z.to_int |> Char.chr))
;;

let hex_bytes value =
  let value =
    match String.length value >= 2 && String.sub value 0 2 = "0x" with
    | true -> String.sub value 2 (String.length value - 2)
    | false -> value
  in
  let hex_value = function
    | '0' .. '9' as digit -> Char.code digit - Char.code '0'
    | 'a' .. 'f' as digit -> Char.code digit - Char.code 'a' + 10
    | 'A' .. 'F' as digit -> Char.code digit - Char.code 'A' + 10
    | _ -> -1
  in
  match String.length value mod 2 with
  | 1 -> Error ()
  | 0 ->
    let output = Bytes.create (String.length value / 2) in
    let rec decode index =
      match index >= Bytes.length output with
      | true -> Ok output
      | false ->
        let high = hex_value value.[index * 2] in
        let low = hex_value value.[(index * 2) + 1] in
        (match high < 0 || low < 0 with
         | true -> Error ()
         | false ->
           Bytes.set output index (Char.chr ((high lsl 4) lor low));
           decode (index + 1))
    in
    decode 0
  | _ -> Error ()
;;

let uint_value = function
  | `Int number -> Ok (Z.of_int number)
  | `Intlit number ->
    (try Ok (Z.of_string number) with
     | Invalid_argument _ -> Error ())
  | _ -> Error ()
;;

let encode_value field value =
  let invalid () = Error (Invalid_field field.name) in
  match field.kind, value with
  | String, `String text -> Ok (Keccak256.digest text |> Bytes.of_string)
  | Address, `String text ->
    (match hex_bytes text with
     | Ok address when Bytes.length address = 20 ->
       let word = Bytes.make 32 '\000' in
       Bytes.blit address 0 word 12 20;
       Ok word
     | _ -> invalid ())
  | Boolean, `Bool value ->
    let word = Bytes.make 32 '\000' in
    Bytes.set
      word
      31
      (match value with
       | true -> '\001'
       | false -> '\000');
    Ok word
  | (Uint64 | Uint256), numeric ->
    (match uint_value numeric with
     | Ok number when Z.sign number >= 0 && Z.numbits number <= 256 ->
       (match field.kind with
        | Uint64 when Z.numbits number > 64 -> invalid ()
        | _ -> word_of_z number)
     | _ -> invalid ())
  | Bytes32, `String text ->
    (match hex_bytes text with
     | Ok raw when Bytes.length raw = 32 -> Ok raw
     | _ -> invalid ())
  | _ -> invalid ()
;;

let encode_type struct_name fields =
  let field_types =
    List.map (fun field -> type_name_of_kind field.kind ^ " " ^ field.name) fields
  in
  struct_name ^ "(" ^ String.concat "," field_types ^ ")"
;;

let struct_hash ~type_name:struct_name fields message =
  let message_fields =
    match message with
    | `Assoc fields -> fields
    | _ -> []
  in
  let rec encode_fields = function
    | [] -> Ok []
    | field :: tail ->
      (match List.assoc_opt field.name message_fields with
       | None -> Error (Missing_field field.name)
       | Some value ->
         (match encode_value field value with
          | Error error -> Error error
          | Ok encoded ->
            (match encode_fields tail with
             | Error error -> Error error
             | Ok rest -> Ok (encoded :: rest))))
  in
  match encode_fields fields with
  | Error error -> Error error
  | Ok encoded ->
    let type_hash = Keccak256.digest (encode_type struct_name fields) in
    let preimage = Bytes.concat Bytes.empty (Bytes.of_string type_hash :: encoded) in
    Ok (Keccak256.digest_bytes preimage)
;;

let digest ~domain_name ~chain_id ~primary_type ~fields ~message =
  let domain_fields =
    [ { name = "name"; kind = String }
    ; { name = "version"; kind = String }
    ; { name = "chainId"; kind = Uint256 }
    ; { name = "verifyingContract"; kind = Address }
    ]
  in
  let domain_message =
    `Assoc
      [ "name", `String domain_name
      ; "version", `String "1"
      ; "chainId", `Intlit (Z.to_string chain_id)
      ; "verifyingContract", `String "0x0000000000000000000000000000000000000000"
      ]
  in
  match struct_hash ~type_name:"EIP712Domain" domain_fields domain_message with
  | Error error -> Error error
  | Ok domain_hash ->
    (match struct_hash ~type_name:primary_type fields message with
     | Error error -> Error error
     | Ok message_hash ->
       let preimage = Bytes.create 66 in
       Bytes.set preimage 0 '\x19';
       Bytes.set preimage 1 '\x01';
       Bytes.blit domain_hash 0 preimage 2 32;
       Bytes.blit message_hash 0 preimage 34 32;
       Ok (Keccak256.digest_bytes preimage))
;;
