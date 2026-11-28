(** Interpret the interactive command algebra through replaceable capabilities. *)

type input = (Command.t, Command.error) result

(** Required interaction capability. [read] returns [None] at end of input;
    parsing errors remain explicit. [write] interprets a reply description. *)
module type Interaction = sig
  val read : unit -> input option
  val write : Reply.t -> unit
end

(** Startup validation. The REPL reports each completed self-test and does not
    read a command unless this capability succeeds. *)
module type Startup_check = sig
  val run : report:(string -> unit) -> (unit, string) result
end

(** A REPL interpreter over an input/output capability and an order-submission
    capability. The application contains no direct terminal or exchange I/O. *)
module Make
    (Interaction : Interaction)
    (Order_submission : Hl_ports.Order_submission.S)
    (Read_queries : Hl_ports.Read_queries.S)
    (Startup_check : Startup_check) : sig
  (** Runs until the interaction returns end-of-input or the user requests quit.
      Order and transport outcomes are returned to the interaction as reply
      descriptions. *)
  val run : unit -> unit
end
