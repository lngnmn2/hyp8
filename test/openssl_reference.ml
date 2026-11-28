open Ctypes

type api =
  { library : Dl.library
  ; md_fetch : unit ptr -> string -> char ptr -> unit ptr
  ; md_free : unit ptr -> unit
  ; md_context_new : unit -> unit ptr
  ; md_context_free : unit ptr -> unit
  ; digest_init : unit ptr -> unit ptr -> unit ptr -> int
  ; digest_update : unit ptr -> char ptr -> Unsigned.Size_t.t -> int
  ; digest_final : unit ptr -> char ptr -> Unsigned.UInt.t ptr -> int
  ; bn_from_bytes : char ptr -> int -> unit ptr -> unit ptr
  ; bn_free : unit ptr -> unit
  ; bn_context_new : unit -> unit ptr
  ; bn_context_free : unit ptr -> unit
  ; ec_group_new : int -> unit ptr
  ; ec_group_free : unit ptr -> unit
  ; ec_point_new : unit ptr -> unit ptr
  ; ec_point_free : unit ptr -> unit
  ; ec_point_mul : unit ptr -> unit ptr -> unit ptr -> unit ptr -> unit ptr -> unit ptr -> int
  ; ec_point_oct2point :
      unit ptr -> unit ptr -> char ptr -> Unsigned.Size_t.t -> unit ptr -> int
  ; ec_point_point2oct :
      unit ptr -> unit ptr -> int -> char ptr -> Unsigned.Size_t.t -> unit ptr -> Unsigned.Size_t.t
  ; ec_key_new : int -> unit ptr
  ; ec_key_free : unit ptr -> unit
  ; ec_key_set_public_key : unit ptr -> unit ptr -> int
  ; ecdsa_sig_new : unit -> unit ptr
  ; ecdsa_sig_free : unit ptr -> unit
  ; ecdsa_sig_set0 : unit ptr -> unit ptr -> unit ptr -> int
  ; ecdsa_do_verify : char ptr -> int -> unit ptr -> unit ptr -> int
  }

let bind_api () =
  let rec load = function
    | [] -> failwith "libcrypto shared library was not found"
    | filename :: rest ->
      (try Dl.dlopen ~filename ~flags:[ Dl.RTLD_NOW; Dl.RTLD_LOCAL ] with
       | _ -> load rest)
  in
  let library = load [ "libcrypto.so.3"; "libcrypto.so"; "libcrypto.dylib" ] in
  let foreign name signature = Foreign.foreign ~from:library name signature in
  { library
  ; md_fetch =
      foreign
        "EVP_MD_fetch"
        (ptr void @-> string @-> ptr char @-> returning (ptr void))
  ; md_free = foreign "EVP_MD_free" (ptr void @-> returning void)
  ; md_context_new = foreign "EVP_MD_CTX_new" (void @-> returning (ptr void))
  ; md_context_free = foreign "EVP_MD_CTX_free" (ptr void @-> returning void)
  ; digest_init =
      foreign
        "EVP_DigestInit_ex2"
        (ptr void @-> ptr void @-> ptr void @-> returning int)
  ; digest_update =
      foreign "EVP_DigestUpdate" (ptr void @-> ptr char @-> size_t @-> returning int)
  ; digest_final =
      foreign
        "EVP_DigestFinal_ex"
        (ptr void @-> ptr char @-> ptr uint @-> returning int)
  ; bn_from_bytes =
      foreign "BN_bin2bn" (ptr char @-> int @-> ptr void @-> returning (ptr void))
  ; bn_free = foreign "BN_free" (ptr void @-> returning void)
  ; bn_context_new = foreign "BN_CTX_new" (void @-> returning (ptr void))
  ; bn_context_free = foreign "BN_CTX_free" (ptr void @-> returning void)
  ; ec_group_new =
      foreign "EC_GROUP_new_by_curve_name" (int @-> returning (ptr void))
  ; ec_group_free = foreign "EC_GROUP_free" (ptr void @-> returning void)
  ; ec_point_new = foreign "EC_POINT_new" (ptr void @-> returning (ptr void))
  ; ec_point_free = foreign "EC_POINT_free" (ptr void @-> returning void)
  ; ec_point_mul =
      foreign
        "EC_POINT_mul"
        (ptr void
         @-> ptr void
         @-> ptr void
         @-> ptr void
         @-> ptr void
         @-> ptr void
         @-> returning int)
  ; ec_point_oct2point =
      foreign
        "EC_POINT_oct2point"
        (ptr void @-> ptr void @-> ptr char @-> size_t @-> ptr void @-> returning int)
  ; ec_point_point2oct =
      foreign
        "EC_POINT_point2oct"
        (ptr void
         @-> ptr void
         @-> int
         @-> ptr char
         @-> size_t
         @-> ptr void
         @-> returning size_t)
  ; ec_key_new = foreign "EC_KEY_new_by_curve_name" (int @-> returning (ptr void))
  ; ec_key_free = foreign "EC_KEY_free" (ptr void @-> returning void)
  ; ec_key_set_public_key =
      foreign "EC_KEY_set_public_key" (ptr void @-> ptr void @-> returning int)
  ; ecdsa_sig_new = foreign "ECDSA_SIG_new" (void @-> returning (ptr void))
  ; ecdsa_sig_free = foreign "ECDSA_SIG_free" (ptr void @-> returning void)
  ; ecdsa_sig_set0 =
      foreign "ECDSA_SIG_set0" (ptr void @-> ptr void @-> ptr void @-> returning int)
  ; ecdsa_do_verify =
      foreign
        "ECDSA_do_verify"
        (ptr char @-> int @-> ptr void @-> ptr void @-> returning int)
  }
;;

let api = lazy (bind_api ())
let secp256k1_nid = 714

let require operation code =
  if code <> 1 then failwith (operation ^ " failed in OpenSSL (code " ^ string_of_int code ^ ")")
;;

let with_bytes value continue =
  let length = Bytes.length value in
  let storage = CArray.make char (max 1 length) in
  for index = 0 to length - 1 do
    CArray.set storage index (Bytes.get value index)
  done;
  continue (CArray.start storage) length
;;

let keccak256 input =
  let api = Lazy.force api in
  let algorithm = api.md_fetch (from_voidp void null) "KECCAK-256" (from_voidp char null) in
  if is_null algorithm then failwith "OpenSSL default provider has no KECCAK-256 digest";
  Fun.protect
    ~finally:(fun () -> api.md_free algorithm)
    (fun () ->
       let context = api.md_context_new () in
       if is_null context then failwith "EVP_MD_CTX_new failed";
       Fun.protect
         ~finally:(fun () -> api.md_context_free context)
         (fun () ->
            require "EVP_DigestInit_ex2" (api.digest_init context algorithm (from_voidp void null));
            with_bytes input (fun data length ->
              require
                "EVP_DigestUpdate"
                (api.digest_update context data (Unsigned.Size_t.of_int length)));
            let output = CArray.make char 32 in
            let output_length = allocate uint Unsigned.UInt.zero in
            require
              "EVP_DigestFinal_ex"
              (api.digest_final context (CArray.start output) output_length);
            if Unsigned.UInt.to_int !@output_length <> 32 then
              failwith "OpenSSL KECCAK-256 returned a non-32-byte digest";
            Bytes.init 32 (CArray.get output)))
;;

let secp256k1_public_key private_key =
  if Bytes.length private_key <> 32 then invalid_arg "private key must contain 32 bytes";
  let api = Lazy.force api in
  let group = api.ec_group_new secp256k1_nid in
  if is_null group then failwith "OpenSSL could not create the secp256k1 group";
  Fun.protect
    ~finally:(fun () -> api.ec_group_free group)
    (fun () ->
       let context = api.bn_context_new () in
       if is_null context then failwith "BN_CTX_new failed";
       Fun.protect
         ~finally:(fun () -> api.bn_context_free context)
         (fun () ->
            with_bytes private_key (fun private_key_pointer length ->
              let scalar = api.bn_from_bytes private_key_pointer length (from_voidp void null) in
              if is_null scalar then failwith "BN_bin2bn failed for private key";
              Fun.protect
                ~finally:(fun () -> api.bn_free scalar)
                (fun () ->
                   let point = api.ec_point_new group in
                   if is_null point then failwith "EC_POINT_new failed";
                   Fun.protect
                     ~finally:(fun () -> api.ec_point_free point)
                     (fun () ->
                        require
                          "EC_POINT_mul"
                          (api.ec_point_mul
                             group
                             point
                             scalar
                             (from_voidp void null)
                             (from_voidp void null)
                             context);
                        let output = CArray.make char 65 in
                        let length =
                          api.ec_point_point2oct
                            group
                            point
                            4
                            (CArray.start output)
                            (Unsigned.Size_t.of_int 65)
                            context
                          |> Unsigned.Size_t.to_int
                        in
                        if length <> 65 then
                          failwith "OpenSSL returned a malformed secp256k1 public key";
                        Bytes.init 65 (CArray.get output))))))
;;

let verify_secp256k1 ~public_key ~digest ~r ~s =
  if Bytes.length public_key <> 65
     || Bytes.get public_key 0 <> '\004'
     || Bytes.length digest <> 32
     || Bytes.length r <> 32
     || Bytes.length s <> 32
  then invalid_arg "invalid public key, digest, or ECDSA component length";
  let api = Lazy.force api in
  let group = api.ec_group_new secp256k1_nid in
  if is_null group then failwith "OpenSSL could not create the secp256k1 group";
  Fun.protect
    ~finally:(fun () -> api.ec_group_free group)
    (fun () ->
       let context = api.bn_context_new () in
       if is_null context then failwith "BN_CTX_new failed";
       Fun.protect
         ~finally:(fun () -> api.bn_context_free context)
         (fun () ->
            let point = api.ec_point_new group in
            if is_null point then failwith "EC_POINT_new failed";
            Fun.protect
              ~finally:(fun () -> api.ec_point_free point)
              (fun () ->
                 with_bytes public_key (fun public_key_pointer length ->
                   require
                     "EC_POINT_oct2point"
                     (api.ec_point_oct2point
                        group
                        point
                        public_key_pointer
                        (Unsigned.Size_t.of_int length)
                        context));
                 let key = api.ec_key_new secp256k1_nid in
                 if is_null key then failwith "EC_KEY_new_by_curve_name failed";
                 Fun.protect
                   ~finally:(fun () -> api.ec_key_free key)
                   (fun () ->
                      require "EC_KEY_set_public_key" (api.ec_key_set_public_key key point);
                      let signature = api.ecdsa_sig_new () in
                      if is_null signature then failwith "ECDSA_SIG_new failed";
                      Fun.protect
                        ~finally:(fun () -> api.ecdsa_sig_free signature)
                        (fun () ->
                           with_bytes r (fun r_pointer length ->
                             let r_value = api.bn_from_bytes r_pointer length (from_voidp void null) in
                             if is_null r_value then failwith "BN_bin2bn failed for r";
                             with_bytes s (fun s_pointer length ->
                               let s_value = api.bn_from_bytes s_pointer length (from_voidp void null) in
                               if is_null s_value then (
                                 api.bn_free r_value;
                                 failwith "BN_bin2bn failed for s");
                               let ownership_transferred = ref false in
                               Fun.protect
                                 ~finally:(fun () ->
                                   if not !ownership_transferred then (
                                     api.bn_free r_value;
                                     api.bn_free s_value))
                                 (fun () ->
                                    require
                                      "ECDSA_SIG_set0"
                                      (api.ecdsa_sig_set0 signature r_value s_value);
                                    ownership_transferred := true;
                                    let verification =
                                      with_bytes digest (fun digest_pointer length ->
                                        api.ecdsa_do_verify
                                          digest_pointer
                                          length
                                          signature
                                          key)
                                    in
                                    verification = 1))))))))
;;
