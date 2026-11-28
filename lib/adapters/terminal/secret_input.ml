let read_hidden ~prompt =
  match Core_unix.isatty Core_unix.stdin with
  | false -> Error "private key entry requires an interactive terminal"
  | true ->
    (try
       let original = Core_unix.Terminal_io.tcgetattr Core_unix.stdin in
       let hidden = { original with c_echo = false; c_echonl = false } in
       Core.Out_channel.output_string Core.Out_channel.stdout prompt;
       Core.Out_channel.flush Core.Out_channel.stdout;
       Core_unix.Terminal_io.tcsetattr
         hidden
         Core_unix.stdin
         ~mode:Core_unix.Terminal_io.TCSAFLUSH;
       let input =
         Fun.protect
           ~finally:(fun () ->
             Core_unix.Terminal_io.tcsetattr
               original
               Core_unix.stdin
               ~mode:Core_unix.Terminal_io.TCSAFLUSH;
             Core.Out_channel.output_string Core.Out_channel.stdout "\n";
             Core.Out_channel.flush Core.Out_channel.stdout)
           (fun () -> Core.In_channel.input_line Core.In_channel.stdin)
       in
       match input with
       | Some value -> Ok value
       | None -> Error "no private key was entered"
     with
     | exception_value -> Error (Printexc.to_string exception_value))
;;
