type tag = |
type model = Waiting | Showing of Ui_trends.t | Unavailable of string
type msg = Host of tag Ui_session.event

let init = Waiting

(* A new result from the host starts the page over. *)
let update model (Host event : msg) =
  match event with
  | Tool_result { is_error = true; text; _ } -> Unavailable text
  | Tool_result { structured_content = Some json; _ } -> (
      match Ui_trends.decode json with
      | Ok trends -> Showing trends
      | Error error -> Unavailable (Ui_decode.error_to_string error))
  | Tool_result { structured_content = None; _ } ->
      Unavailable "The result has no trends."
  | Tool_cancelled _ when model = Waiting ->
      Unavailable "The request was cancelled."
  | _ -> model
