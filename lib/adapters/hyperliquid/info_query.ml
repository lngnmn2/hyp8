type t =
  { path_value : string
  ; payload : Yojson.Safe.t
  }

type error =
  | Unknown_query of string
  | Invalid_request of string

let ( let* ) result continue = Result.bind result continue

let field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None
;;

let require name value =
  match field name value with
  | Some field_value -> Ok field_value
  | None -> Error (Invalid_request ("missing field " ^ name))
;;

let string_field name value =
  let* field_value = require name value in
  match field_value with
  | `String _ -> Ok field_value
  | _ -> Error (Invalid_request (name ^ " must be a string"))
;;

let int_field name value =
  let* field_value = require name value in
  match field_value with
  | `Int _ | `Intlit _ -> Ok field_value
  | _ -> Error (Invalid_request (name ^ " must be an integer"))
;;

let query payload = Ok { path_value = "/info"; payload = `Assoc payload }

let of_sdk_call ~name ~request =
  match name with
  | "info_user_state" ->
    let* user = string_field "user" request in
    let* dex = string_field "dex" request in
    query [ "type", `String "clearinghouseState"; "user", user; "dex", dex ]
  | "info_spot_user_state" ->
    let* user = string_field "user" request in
    query [ "type", `String "spotClearinghouseState"; "user", user ]
  | "info_open_orders" ->
    let* user = string_field "user" request in
    let* dex = string_field "dex" request in
    query [ "type", `String "openOrders"; "user", user; "dex", dex ]
  | "info_frontend_open_orders" ->
    let* user = string_field "user" request in
    let* dex = string_field "dex" request in
    query [ "type", `String "frontendOpenOrders"; "user", user; "dex", dex ]
  | "info_all_mids" ->
    let* dex = string_field "dex" request in
    query [ "type", `String "allMids"; "dex", dex ]
  | "info_user_fills" ->
    let* user = string_field "user" request in
    query [ "type", `String "userFills"; "user", user ]
  | "info_user_fills_by_time" ->
    let* user = string_field "user" request in
    let* start_time = int_field "start_time" request in
    let end_time =
      match field "end_time" request with
      | None | Some `Null -> Ok `Null
      | Some (`Int _ as value) | Some (`Intlit _ as value) -> Ok value
      | Some _ -> Error (Invalid_request "end_time must be an integer or null")
    in
    let* end_time = end_time in
    let aggregate_by_time =
      match field "aggregate_by_time" request with
      | None -> Ok (`Bool false)
      | Some (`Bool _ as value) -> Ok value
      | Some _ -> Error (Invalid_request "aggregate_by_time must be a boolean")
    in
    let* aggregate_by_time = aggregate_by_time in
    query
      [ "type", `String "userFillsByTime"
      ; "user", user
      ; "startTime", start_time
      ; "endTime", end_time
      ; "aggregateByTime", aggregate_by_time
      ]
  | "info_meta" ->
    let* dex =
      match field "dex" request with
      | None -> Ok (`String "")
      | Some (`String _ as value) -> Ok value
      | Some _ -> Error (Invalid_request "dex must be a string")
    in
    query [ "type", `String "meta"; "dex", dex ]
  | "info_spot_meta" -> query [ "type", `String "spotMeta" ]
  | _ -> Error (Unknown_query name)
;;

let path request = request.path_value
let to_json request = request.payload
