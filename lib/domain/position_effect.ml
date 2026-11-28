type t =
  | May_open_or_close
  | Reduce_only

let equal left right =
  match left, right with
  | May_open_or_close, May_open_or_close | Reduce_only, Reduce_only -> true
  | May_open_or_close, Reduce_only | Reduce_only, May_open_or_close -> false
;;

let pp formatter = function
  | May_open_or_close -> ()
  | Reduce_only -> Format.fprintf formatter " reduce-only"
;;
