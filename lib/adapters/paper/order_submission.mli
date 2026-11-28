(** Local order preview implementation. It never contacts an exchange and never
    reports a fill or live submission. *)
include Hl_ports.Order_submission.S
