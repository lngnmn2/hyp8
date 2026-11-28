(** Read a terminal line without echoing its contents. *)
val read_hidden : prompt:string -> (string, string) result
