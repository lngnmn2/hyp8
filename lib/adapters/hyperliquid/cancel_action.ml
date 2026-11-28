module Common = Exchange_action_common

let ( let* ) result continue = Result.bind result continue

let of_call ~context ~name ~request =
  let open Common in
  let* fields = object_fields request in
  match name with
  | "cancel" | "bulk_cancel" | "cancel_by_cloid" | "bulk_cancel_by_cloid" ->
    let* cancels =
      match name with
      | "cancel" | "cancel_by_cloid" -> Ok [ request ]
      | _ -> array_field "cancels" fields
    in
    let rec encode_cancels = function
      | [] -> Ok []
      | cancel :: rest ->
        let* cancel_fields = object_fields cancel in
        let* coin = string_field "coin" cancel_fields in
        let* asset = market_asset context coin in
        let* wire =
          match name with
          | "cancel" | "bulk_cancel" ->
            let* oid = required "oid" cancel_fields in
            let* oid = int_value oid in
            Ok (`Assoc [ "a", `Int asset; "o", `Int oid ])
          | "cancel_by_cloid" | "bulk_cancel_by_cloid" ->
            let* cloid = string_field "cloid" cancel_fields in
            Ok (`Assoc [ "asset", `Int asset; "cloid", `String cloid ])
          | _ -> Error (Unknown_operation name)
        in
        let* tail = encode_cancels rest in
        Ok (wire :: tail)
    in
    let* cancels = encode_cancels cancels in
    let kind =
      match name with
      | "cancel_by_cloid" | "bulk_cancel_by_cloid" -> "cancelByCloid"
      | _ -> "cancel"
    in
    Ok (`Assoc [ "type", `String kind; "cancels", `List cancels ])
  | "schedule_cancel" ->
    let* time = required "time" fields in
    Ok (`Assoc [ "type", `String "scheduleCancel"; "time", time ])
  | _ -> Error (Unknown_operation name)
;;
