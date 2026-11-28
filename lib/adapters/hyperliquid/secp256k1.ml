open Ctypes

type error =
  | Invalid_private_key
  | Invalid_digest
  | Invalid_signature
  | Unsupported_recovery_id of int
  | Backend_unavailable of string

type signature =
  { compact : bytes
  ; recovery_id : int
  ; r_value : string
  ; s_value : string
  }

type api =
  { context : unit ptr
  ; _library : Dl.library
  ; verify_secret : unit ptr -> char ptr -> int
  ; create_public : unit ptr -> char ptr -> char ptr -> int
  ; serialize_public :
      unit ptr
      -> char ptr
      -> Unsigned.Size_t.t ptr
      -> char ptr
      -> Unsigned.UInt32.t
      -> int
  ; sign_recoverable :
      unit ptr -> char ptr -> char ptr -> char ptr -> unit ptr -> unit ptr -> int
  ; serialize_signature : unit ptr -> char ptr -> int ptr -> char ptr -> int
  ; parse_signature : unit ptr -> char ptr -> char ptr -> int -> int
  ; recover_public : unit ptr -> char ptr -> char ptr -> char ptr -> int
  }

let bind_api () =
  let library =
    let rec load = function
      | [] -> failwith "libsecp256k1 shared library was not found"
      | filename :: tail ->
        (try Dl.dlopen ~filename ~flags:[ Dl.RTLD_NOW; Dl.RTLD_LOCAL ] with
         | _ -> load tail)
    in
    load [ "libsecp256k1.so.0"; "libsecp256k1.so"; "libsecp256k1.dylib" ]
  in
  let foreign = Foreign.foreign ~from:library in
  let context_create =
    foreign "secp256k1_context_create" (uint32_t @-> returning (ptr void))
  in
  let context_destroy =
    foreign "secp256k1_context_destroy" (ptr void @-> returning void)
  in
  let verify_secret =
    foreign "secp256k1_ec_seckey_verify" (ptr void @-> ptr char @-> returning int)
  in
  let create_public =
    foreign
      "secp256k1_ec_pubkey_create"
      (ptr void @-> ptr char @-> ptr char @-> returning int)
  in
  let serialize_public =
    foreign
      "secp256k1_ec_pubkey_serialize"
      (ptr void @-> ptr char @-> ptr size_t @-> ptr char @-> uint32_t @-> returning int)
  in
  let sign_recoverable =
    foreign
      "secp256k1_ecdsa_sign_recoverable"
      (ptr void
       @-> ptr char
       @-> ptr char
       @-> ptr char
       @-> ptr void
       @-> ptr void
       @-> returning int)
  in
  let serialize_signature =
    foreign
      "secp256k1_ecdsa_recoverable_signature_serialize_compact"
      (ptr void @-> ptr char @-> ptr int @-> ptr char @-> returning int)
  in
  let parse_signature =
    foreign
      "secp256k1_ecdsa_recoverable_signature_parse_compact"
      (ptr void @-> ptr char @-> ptr char @-> int @-> returning int)
  in
  let recover_public =
    foreign
      "secp256k1_ecdsa_recover"
      (ptr void @-> ptr char @-> ptr char @-> ptr char @-> returning int)
  in
  let context = context_create (Unsigned.UInt32.of_int 1) in
  (match is_null context with
   | true -> failwith "libsecp256k1 could not create a context"
   | false -> ());
  at_exit (fun () -> context_destroy context);
  { context
  ; _library = library
  ; verify_secret
  ; create_public
  ; serialize_public
  ; sign_recoverable
  ; serialize_signature
  ; parse_signature
  ; recover_public
  }
;;

let api =
  lazy
    (try Ok (bind_api ()) with
     | exception_value -> Error (Backend_unavailable (Printexc.to_string exception_value)))
;;

let char_array value =
  let output = CArray.make char (Bytes.length value) in
  for index = 0 to Bytes.length value - 1 do
    CArray.set output index (Bytes.get value index)
  done;
  output
;;

let bytes_of_array source length = Bytes.init length (CArray.get source)

let with_api continue =
  match Lazy.force api with
  | Error error -> Error error
  | Ok api -> continue api
;;

let serialize_public api public_key =
  let output = CArray.make char 65 in
  let length = allocate size_t (Unsigned.Size_t.of_int 65) in
  match
    api.serialize_public
      api.context
      (CArray.start output)
      length
      (CArray.start public_key)
      (Unsigned.UInt32.of_int 2)
  with
  | 0 -> Error Invalid_signature
  | _ ->
    (match Unsigned.Size_t.to_int !@length with
     | 65 -> Ok (bytes_of_array output 65)
     | _ -> Error Invalid_signature)
;;

let public_key ~private_key =
  match Bytes.length private_key = 32 with
  | false -> Error Invalid_private_key
  | true ->
    with_api (fun api ->
      let secret = char_array private_key in
      match api.verify_secret api.context (CArray.start secret) with
      | 0 -> Error Invalid_private_key
      | _ ->
        let public_key = CArray.make char 64 in
        (match
           api.create_public api.context (CArray.start public_key) (CArray.start secret)
         with
         | 0 -> Error Invalid_private_key
         | _ -> serialize_public api public_key))
;;

let hex_component value offset length =
  let hex = "0123456789abcdef" in
  let rec first_nonzero index =
    match index >= offset + length with
    | true -> offset + length - 1
    | false ->
      (match Bytes.get value index with
       | '\000' -> first_nonzero (index + 1)
       | _ -> index)
  in
  let start = first_nonzero offset in
  let buffer = Buffer.create (((offset + length - start) * 2) + 2) in
  Buffer.add_string buffer "0x";
  for index = start to offset + length - 1 do
    let byte = Char.code (Bytes.get value index) in
    Buffer.add_char buffer hex.[byte lsr 4];
    Buffer.add_char buffer hex.[byte land 0x0f]
  done;
  let component = Buffer.contents buffer in
  match component.[2] = '0' with
  | true -> "0x" ^ String.sub component 3 (String.length component - 3)
  | false -> component
;;

let sign ~private_key ~digest =
  match Bytes.length private_key, Bytes.length digest with
  | 32, 32 ->
    with_api (fun api ->
      let secret = char_array private_key in
      let message = char_array digest in
      match api.verify_secret api.context (CArray.start secret) with
      | 0 -> Error Invalid_private_key
      | _ ->
        let signature = CArray.make char 65 in
        (match
           api.sign_recoverable
             api.context
             (CArray.start signature)
             (CArray.start message)
             (CArray.start secret)
             (from_voidp void null)
             (from_voidp void null)
         with
         | 0 -> Error Invalid_signature
         | _ ->
           let compact = CArray.make char 64 in
           let recovery_id = allocate int 0 in
           (match
              api.serialize_signature
                api.context
                (CArray.start compact)
                recovery_id
                (CArray.start signature)
            with
            | 0 -> Error Invalid_signature
            | _ ->
              let compact = bytes_of_array compact 64 in
              (match !@recovery_id with
               | recovery_id when recovery_id < 0 || recovery_id > 1 ->
                 Error (Unsupported_recovery_id recovery_id)
               | recovery_id ->
                 Ok
                   { compact
                   ; recovery_id
                   ; r_value = hex_component compact 0 32
                   ; s_value = hex_component compact 32 32
                   }))))
  | _ -> Error Invalid_digest
;;

let recover_public_key ~digest signature =
  match Bytes.length digest, Bytes.length signature.compact with
  | 32, 64 ->
    with_api (fun api ->
      let message = char_array digest in
      let compact = char_array signature.compact in
      let parsed = CArray.make char 65 in
      match
        api.parse_signature
          api.context
          (CArray.start parsed)
          (CArray.start compact)
          signature.recovery_id
      with
      | 0 -> Error Invalid_signature
      | _ ->
        let public_key = CArray.make char 64 in
        (match
           api.recover_public
             api.context
             (CArray.start public_key)
             (CArray.start parsed)
             (CArray.start message)
         with
         | 0 -> Error Invalid_signature
         | _ -> serialize_public api public_key))
  | _ -> Error Invalid_digest
;;

let r signature = signature.r_value
let s signature = signature.s_value
let v signature = signature.recovery_id + 27

let error_to_string = function
  | Invalid_private_key -> "private key must be a valid secp256k1 scalar"
  | Invalid_digest -> "signing digest must contain exactly 32 bytes"
  | Invalid_signature -> "libsecp256k1 could not produce or recover a signature"
  | Unsupported_recovery_id value ->
    "signature uses unsupported Ethereum recovery id " ^ string_of_int value
  | Backend_unavailable message -> "libsecp256k1 is unavailable: " ^ message
;;
