type tag = Load_day
type phase = Waiting | Showing of Ui_today.t | Unavailable of string

type model = {
  phase : phase;
  logged : Ui_meal.meal option;
  clock : float option;
}

type msg = Host of tag Ui_session.event | Tick of float
type effect_ = Tick_after of int | Call_tool of tag * string * Yojson.Safe.t

let tick_ms = 30_000
let init = { phase = Waiting; logged = None; clock = None }
let now model (today : Ui_today.t) = Option.value model.clock ~default:today.now

(* The clock starts with the first day shown and then keeps itself going. *)
let start_clock model =
  if Option.is_none model.clock then [ Tick_after 0 ] else []

let show model json =
  match Ui_today.decode json with
  | Ok today -> ({ model with phase = Showing today }, start_clock model)
  | Error error ->
      ({ model with phase = Unavailable (Ui_decode.error_to_string error) }, [])

let host model (event : tag Ui_session.event) =
  match event with
  | Tool_result { is_error = true; text; _ } ->
      ({ model with phase = Unavailable text }, [])
  | Tool_result { structured_content = Some json; _ } -> (
      (* get_context gives the day; record_meal gives the meal just logged. *)
      match Ui_meal.decode json with
      | Ok (Meal meal) ->
          ( { model with phase = Waiting; logged = Some meal },
            [ Call_tool (Load_day, "get_context", `Assoc []) ] )
      | Ok Deleted | Error _ -> show { model with logged = None } json)
  | Tool_result { structured_content = None; _ } ->
      ({ model with phase = Unavailable "The result has no context." }, [])
  | Tool_cancelled _ when model.phase = Waiting ->
      ({ model with phase = Unavailable "The request was cancelled." }, [])
  | Call_finished (Load_day, json) -> show model json
  | Call_failed (Load_day, reason) ->
      ({ model with phase = Unavailable reason }, [])
  | _ -> (model, [])

let update model = function
  | Host event -> host model event
  | Tick clock -> ({ model with clock = Some clock }, [ Tick_after tick_ms ])
