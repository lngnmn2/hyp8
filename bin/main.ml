module Key_store = Hl_hyperliquid.Key_store.Make (Hl_hyperliquid.Gpg_cli)
module Local_signer = Hl_hyperliquid.Local_signer.Make (Key_store)
module Ethereum_key = Hl_hyperliquid.Ethereum_key

module Startup_check (Key_file : sig
    val path : string
  end) =
struct
  let run ~report =
    match Local_signer.preflight ~path:Key_file.path ~report with
    | Ok () -> Ok ()
    | Error error -> Error (Local_signer.error_to_string error)
  ;;
end

let run_repl key_file =
  let module Startup = Startup_check (struct
      let path = key_file
    end)
  in
  let module Session =
    Hl_application.Repl.Make (Hl_terminal.Interaction) (Hl_paper.Order_submission)
      (Hl_paper.Read_queries)
      (Startup)
  in
  Session.run ()
;;

let read_prompt prompt =
  Core.Out_channel.output_string Core.Out_channel.stdout prompt;
  Core.Out_channel.flush Core.Out_channel.stdout;
  Core.In_channel.input_line Core.In_channel.stdin
;;

let store_key path =
  match read_prompt "Expected account address: " with
  | None -> Error "no expected account address was entered"
  | Some expected_address ->
    (match read_prompt "Expected uncompressed public key (0x04…): " with
     | None -> Error "no expected public key was entered"
     | Some expected_public_key ->
       (match
          Hl_terminal.Secret_input.read_hidden
            ~prompt:"Private key (32-byte hex, input hidden): "
        with
        | Error error -> Error error
        | Ok private_key_hex ->
          (match
             Key_store.store ~path ~private_key_hex ~expected_address ~expected_public_key
           with
           | Error error -> Error (Key_store.error_to_string error)
           | Ok identity ->
             Ok
               ("validated key for "
                ^ Hl_domain.Wallet.to_string identity.Ethereum_key.address
                ^ " with public key "
                ^ identity.Ethereum_key.public_key
                ^ "; encrypted file written to "
                ^ path))))
;;

let usage () =
  "Usage:\n"
  ^ "  hl_assistant [--key-file path]  run the REPL after GPG key self-tests\n"
  ^ "  hl_assistant --store-key [path]  validate and encrypt a private key\n"
  ^ "  hl_assistant --help          show this message"
;;

let () =
  match Array.to_list Sys.argv |> List.tl with
  | [] -> run_repl Hl_hyperliquid.Key_store.default_path
  | [ "--help" ] ->
    Core.Out_channel.output_string Core.Out_channel.stdout (usage () ^ "\n")
  | [ "--store-key" ] ->
    (match store_key Hl_hyperliquid.Key_store.default_path with
     | Ok message ->
       Core.Out_channel.output_string Core.Out_channel.stdout (message ^ "\n")
     | Error message ->
       Core.Out_channel.output_string
         Core.Out_channel.stderr
         ("Key storage failed: " ^ message ^ "\n");
       exit 2)
  | [ "--store-key"; path ] ->
    (match store_key path with
     | Ok message ->
       Core.Out_channel.output_string Core.Out_channel.stdout (message ^ "\n")
     | Error message ->
       Core.Out_channel.output_string
         Core.Out_channel.stderr
         ("Key storage failed: " ^ message ^ "\n");
       exit 2)
  | [ "--key-file"; path ] -> run_repl path
  | _ ->
    Core.Out_channel.output_string Core.Out_channel.stderr (usage () ^ "\n");
    exit 2
;;
