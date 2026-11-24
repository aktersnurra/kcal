type tag = Record_weight
type phase = Waiting | Showing of Ui_today.t | Unavailable of string
type logged = { id : string; weight_kg : float; measured_at : float }

type model = {
  phase : phase;
  clock : float option;
  weight_input : string;
  input_error : string option;
  recording : Ui_action.t;
  logged : logged option;
}

type msg =
  | Host of tag Ui_session.event
  | Tick of float
  | Weight_input of string
  | Submit_weight

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | Tick_after of int

let tick_ms = 30_000

let init =
  {
    phase = Waiting;
    clock = None;
    weight_input = "";
    input_error = None;
    recording = Ui_action.idle;
    logged = None;
  }

let now model (today : Ui_today.t) = Option.value model.clock ~default:today.now

let logged json =
  let open Ui_decode in
  let* id = field "id" string json in
  let* weight_kg = field "weight_kg" number json in
  let* measured_at = field "measured_at" timestamp json in
  Ok { id; weight_kg; measured_at }

(* The clock starts with the first result and then keeps itself going. *)
let start_clock model =
  if Option.is_none model.clock then [ Tick_after 0 ] else []

let host model (event : tag Ui_session.event) =
  match event with
  | Tool_result { is_error = true; text; _ } ->
      ({ model with phase = Unavailable text }, [])
  | Tool_result { structured_content = Some json; _ } -> (
      match Ui_today.decode json with
      | Ok today ->
          ( { model with phase = Showing today; logged = None },
            start_clock model )
      | Error error ->
          ( { model with phase = Unavailable (Ui_decode.error_to_string error) },
            [] ))
  | Tool_result { structured_content = None; _ } ->
      ({ model with phase = Unavailable "The result has no context." }, [])
  | Tool_cancelled _ when model.phase = Waiting ->
      ({ model with phase = Unavailable "The request was cancelled." }, [])
  | Call_finished (Record_weight, json) -> (
      match logged json with
      | Ok weight ->
          ( {
              model with
              logged = Some weight;
              weight_input = "";
              recording = Ui_action.succeeded model.recording;
            },
            [
              Tell_model
                (Ui_today_view.logged_weight_context ~id:weight.id
                   ~weight_kg:weight.weight_kg);
            ] )
      | Error error ->
          ( {
              model with
              recording =
                Ui_action.failed
                  (Ui_decode.error_to_string error)
                  model.recording;
            },
            [] ))
  | Call_failed (Record_weight, message) ->
      ({ model with recording = Ui_action.failed message model.recording }, [])
  | _ -> (model, [])

let update model = function
  | Host event -> host model event
  | Tick clock -> ({ model with clock = Some clock }, [ Tick_after tick_ms ])
  | Weight_input text ->
      ({ model with weight_input = text; input_error = None }, [])
  | Submit_weight -> (
      match Ui_action.state model.recording with
      | Pending -> (model, [])
      | _ -> (
          match Ui_today_view.parse_weight model.weight_input with
          | Error message -> ({ model with input_error = Some message }, [])
          | Ok kg ->
              let recording, effect_ = Ui_action.press Safe model.recording in
              let effects =
                match effect_ with
                | Call ->
                    [
                      Call_tool
                        ( Record_weight,
                          "record_weight",
                          `Assoc [ ("weight_kg", `Float kg) ] );
                    ]
                | Expire_confirmation_later _ | Nothing -> []
              in
              ({ model with recording; input_error = None }, effects)))
