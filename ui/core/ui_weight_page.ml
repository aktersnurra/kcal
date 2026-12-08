type tag = Remove_weigh_in of string

type phase =
  | Waiting
  | Showing of Ui_weight.weigh_in list
  | Unavailable of string

type model = {
  phase : phase;
  target_kg : float option;
  editing : bool;
  show_all : bool;
  removals : (string * Ui_action.t) list;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Toggle_show_all
  | Press_remove of string
  | Removal_confirmation_expired of string * int

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg

let confirmation_ms = 4000

let init =
  {
    phase = Waiting;
    target_kg = None;
    show_all = false;
    editing = false;
    removals = [];
  }

let removal model id =
  Option.value (List.assoc_opt id model.removals) ~default:Ui_action.idle

let with_removal model id action =
  { model with removals = (id, action) :: List.remove_assoc id model.removals }

let busy model =
  List.exists
    (fun (_, action) -> Ui_action.state action = Pending)
    model.removals

let weigh_ins model =
  match model.phase with Showing weights -> weights | _ -> []

let find model id =
  List.find_opt
    (fun (w : Ui_weight.weigh_in) -> String.equal w.id id)
    (weigh_ins model)

let deleted json =
  match Ui_decode.field "deleted" Ui_decode.bool json with
  | Ok true -> true
  | _ -> false

(* A new result from the host starts the page over. *)
let host model (event : tag Ui_session.event) =
  match event with
  | Tool_result { is_error = true; text; _ } ->
      ({ model with phase = Unavailable text }, [])
  | Tool_result { structured_content = Some json; _ } -> (
      match Ui_weight.decode json with
      | Ok { weights; target_kg } ->
          ( {
              init with
              phase = Showing weights;
              target_kg;
              editing = model.editing;
            },
            [] )
      | Error error ->
          ( { model with phase = Unavailable (Ui_decode.error_to_string error) },
            [] ))
  | Tool_result { structured_content = None; _ } ->
      ({ model with phase = Unavailable "The result has no weigh-ins." }, [])
  | Tool_cancelled _ when model.phase = Waiting ->
      ({ model with phase = Unavailable "The request was cancelled." }, [])
  | Call_finished (Remove_weigh_in id, json) -> (
      match find model id with
      | Some weigh_in when deleted json ->
          let remaining =
            List.filter
              (fun (w : Ui_weight.weigh_in) -> not (String.equal w.id id))
              (weigh_ins model)
          in
          ( {
              model with
              phase = Showing remaining;
              removals = List.remove_assoc id model.removals;
            },
            [ Tell_model (Ui_weight_view.deleted_context weigh_in) ] )
      | _ ->
          ( with_removal model id
              (Ui_action.failed "The weigh-in may not have been deleted."
                 (removal model id)),
            [] ))
  | Call_failed (Remove_weigh_in id, message) ->
      (with_removal model id (Ui_action.failed message (removal model id)), [])
  | _ -> (model, [])

let update model = function
  | Host event -> host model event
  | Toggle_editing -> ({ model with editing = not model.editing }, [])
  | Toggle_show_all -> ({ model with show_all = not model.show_all }, [])
  | Press_remove id when Option.is_some (find model id) && not (busy model) ->
      let action, effect_ = Ui_action.press Destructive (removal model id) in
      let effects =
        match effect_ with
        | Call ->
            [
              Call_tool
                ( Remove_weigh_in id,
                  "delete_weight",
                  `Assoc [ ("id", `String id) ] );
            ]
        | Expire_confirmation_later number ->
            [
              After (confirmation_ms, Removal_confirmation_expired (id, number));
            ]
        | Nothing -> []
      in
      (with_removal model id action, effects)
  | Press_remove _ -> (model, [])
  | Removal_confirmation_expired (id, number) ->
      ( with_removal model id
          (Ui_action.confirmation_expired number (removal model id)),
        [] )
