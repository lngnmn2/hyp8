type error =
  | Process_start_failure of string
  | Process_failure of string
  | Output_limit_exceeded
  | File_failure of string

type child = { wait : unit -> Core_unix.Exit_or_signal.t }

type spawn_result =
  | Spawn_failed of error
  | Spawned of child * error option

let maximum_plaintext_bytes = 16_384
let maximum_ciphertext_bytes = 65_536
let exception_message exception_value = Printexc.to_string exception_value

let close_quietly descriptor =
  try Core_unix.close descriptor with
  | _ -> ()
;;

let write_all descriptor contents =
  let rec write offset =
    match offset >= Bytes.length contents with
    | true -> Ok ()
    | false ->
      let written =
        Core_unix.single_write
          ~pos:offset
          ~len:(Bytes.length contents - offset)
          descriptor
          ~buf:contents
      in
      (match written <= 0 with
       | true -> Error (File_failure "could not write GPG input")
       | false -> write (offset + written))
  in
  try write 0 with
  | exception_value -> Error (File_failure (exception_message exception_value))
;;

let read_output descriptor maximum_bytes =
  let buffer = Buffer.create 512 in
  let chunk = Bytes.create 1024 in
  let rec read total =
    let count = Core_unix.read descriptor ~buf:chunk in
    match count with
    | 0 -> Ok (Bytes.of_string (Buffer.contents buffer))
    | read_count ->
      (match total + read_count > maximum_bytes with
       | true -> Error Output_limit_exceeded
       | false ->
         Buffer.add_subbytes buffer chunk 0 read_count;
         read (total + read_count))
  in
  try read 0 with
  | exception_value -> Error (Process_failure (exception_message exception_value))
;;

let run_process ~arguments ~input ~maximum_output =
  try
    let output_read, output_write = Core_unix.pipe ~close_on_exec:true () in
    let spawn stdin input_write =
      try
        let process =
          Core_unix.create_process_with_fds
            ~prog:"gpg"
            ~args:arguments
            ~stdin
            ~stdout:(Core_unix.Fd_spec.Use_this output_write)
            ~stderr:(Core_unix.Fd_spec.Use_this Core_unix.stderr)
            ()
        in
        close_quietly output_write;
        match input_write with
        | None -> Spawned ({ wait = (fun () -> Core_unix.waitpid process.pid) }, None)
        | Some descriptor ->
          (match input with
           | None ->
             close_quietly descriptor;
             Spawned ({ wait = (fun () -> Core_unix.waitpid process.pid) }, None)
           | Some contents ->
             let write_result = write_all descriptor contents in
             close_quietly descriptor;
             (match write_result with
              | Ok () ->
                Spawned ({ wait = (fun () -> Core_unix.waitpid process.pid) }, None)
              | Error error ->
                Spawned ({ wait = (fun () -> Core_unix.waitpid process.pid) }, Some error)))
      with
      | exception_value ->
        close_quietly output_write;
        (match input_write with
         | Some descriptor -> close_quietly descriptor
         | None -> ());
        Spawn_failed (Process_start_failure (exception_message exception_value))
    in
    let started =
      match input with
      | None -> spawn (Core_unix.Fd_spec.Use_this Core_unix.stdin) None
      | Some _ ->
        let input_read, input_write = Core_unix.pipe ~close_on_exec:true () in
        let started = spawn (Core_unix.Fd_spec.Use_this input_read) (Some input_write) in
        close_quietly input_read;
        started
    in
    match started with
    | Spawn_failed error ->
      close_quietly output_read;
      Error error
    | Spawned (process, write_error) ->
      (match read_output output_read maximum_output with
       | Error error ->
         close_quietly output_read;
         ignore (process.wait ());
         Error error
       | Ok output ->
         close_quietly output_read;
         let status = process.wait () in
         (match write_error, status with
          | Some error, _ -> Error error
          | None, Ok () -> Ok output
          | None, Error _ ->
            Error
              (Process_failure
                 (Core_unix.Exit_or_signal.to_string_hum status ^ ": gpg command failed"))))
  with
  | exception_value -> Error (Process_start_failure (exception_message exception_value))
;;

let atomic_write path contents =
  try
    let directory = Filename.dirname path in
    let prefix = "." ^ Filename.basename path ^ "." in
    let temporary_path, output =
      Filename.open_temp_file ~temp_dir:directory ~perms:0o600 prefix ".tmp"
    in
    let cleanup () =
      (try close_out output with
       | _ -> ());
      try Sys.remove temporary_path with
      | _ -> ()
    in
    try
      output_bytes output contents;
      flush output;
      close_out output;
      Core_unix.rename ~src:temporary_path ~dst:path;
      Ok ()
    with
    | exception_value ->
      cleanup ();
      Error (File_failure (exception_message exception_value))
  with
  | exception_value -> Error (File_failure (exception_message exception_value))
;;

let encrypt ~path ~plaintext =
  let arguments =
    [ "--quiet"; "--symmetric"; "--cipher-algo"; "AES256"; "--output"; "-" ]
  in
  match
    run_process
      ~arguments
      ~input:(Some plaintext)
      ~maximum_output:maximum_ciphertext_bytes
  with
  | Error error -> Error error
  | Ok ciphertext -> atomic_write path ciphertext
;;

let decrypt ~path =
  let arguments = [ "--quiet"; "--decrypt"; "--output"; "-"; "--"; path ] in
  run_process ~arguments ~input:None ~maximum_output:maximum_plaintext_bytes
;;

let error_to_string = function
  | Process_start_failure message -> "could not start gpg: " ^ message
  | Process_failure message -> "gpg failed: " ^ message
  | Output_limit_exceeded -> "gpg output exceeded the key-record size limit"
  | File_failure message -> "could not safely write the encrypted key file: " ^ message
;;
