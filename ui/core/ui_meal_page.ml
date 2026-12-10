type tag = Remove_item of string | Delete_meal | Reload

type phase =
  | Waiting
  | Showing of Ui_meal.meal
  | Deleted of Ui_meal.meal
  | Unavailable of string

type model = {
  phase : phase;
  editing : bool;
  show_all : bool;
  removals : (string * Ui_action.t) list;
  deletion : Ui_action.t;
  refreshes : Ui_session.app_call list;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Toggle_show_all
  | Press_remove of string
  | Press_delete
  | Removal_confirmation_expired of string * int
  | Deletion_confirmation_expired of int

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg
  | Answer of { call : Ui_session.app_call; text : string; is_error : bool }
  | Offer_tools of Ui_session.app_tool list

let shown_items = 3
let confirmation_ms = 4000

let refresh_tool : Ui_session.app_tool =
  {
    name = "refresh";
    title = "Refresh the meal card";
    description =
      "Show the meal's latest saved state in this card; call it after changing \
       the meal.";
  }

let refresh_tool_for (meal : Ui_meal.meal) =
  {
    refresh_tool with
    description =
      Printf.sprintf
        "Show meal %s (%s) as last saved in this card; call it after any \
         change to meal %s."
        meal.id (Ui_meal_view.title meal) meal.id;
  }

let missing_meal = "record not found"

let init =
  {
    phase = Waiting;
    editing = false;
    show_all = false;
    removals = [];
    deletion = Ui_action.idle;
    refreshes = [];
  }

let removal model id =
  Option.value (List.assoc_opt id model.removals) ~default:Ui_action.idle

let with_removal model id action =
  { model with removals = (id, action) :: List.remove_assoc id model.removals }

let busy model =
  let pending action = Ui_action.state action = Pending in
  pending model.deletion || model.refreshes <> []
  || List.exists (fun (_, action) -> pending action) model.removals

let can_remove_items (meal : Ui_meal.meal) = List.length meal.items > 1

let decode_meal json =
  match Ui_meal.decode json with
  | Ok (Meal meal) -> Ok meal
  | Ok Deleted -> Error "the result is a deleted meal, not a meal"
  | Error error -> Error (Ui_decode.error_to_string error)

(* A new meal from the host starts the card over. *)
let show model json =
  match decode_meal json with
  | Ok meal -> { init with phase = Showing meal; editing = model.editing }
  | Error reason -> { model with phase = Unavailable reason }

let press action ~on_call ~on_expiry =
  let action, effect_ = Ui_action.press Destructive action in
  match effect_ with
  | Call -> (action, [ on_call ])
  | Expire_confirmation_later number ->
      (action, [ After (confirmation_ms, on_expiry number) ])
  | Nothing -> (action, [])

let answer_all calls ~text ~is_error =
  List.rev_map (fun call -> Answer { call; text; is_error }) calls

let refresh model call =
  let refuse text = (model, [ Answer { call; text; is_error = true } ]) in
  match model.phase with
  | Showing _ when model.refreshes <> [] ->
      ({ model with refreshes = call :: model.refreshes }, [])
  | Showing _ when busy model ->
      refuse "The card is saving the user's change; call refresh again shortly."
  | Showing meal ->
      ( { model with refreshes = [ call ] },
        [ Call_tool (Reload, "get_meal", `Assoc [ ("id", `String meal.id) ]) ]
      )
  | Deleted meal ->
      ( model,
        [
          Answer
            {
              call;
              text = Ui_meal_view.deleted_meal_shown meal;
              is_error = false;
            };
        ] )
  | Waiting -> refuse "The card has not loaded its meal yet."
  | Unavailable _ ->
      refuse "The card could not load its meal, so there is nothing to refresh."

let host model (event : tag Ui_session.event) =
  match (event, model.phase) with
  | App_tool_called (call, _), _ -> refresh model call
  | Call_finished (Reload, json), _ -> (
      let calls = model.refreshes and model = { model with refreshes = [] } in
      match decode_meal json with
      | Ok meal ->
          ( { model with phase = Showing meal; removals = [] },
            answer_all calls
              ~text:(Ui_meal_view.shown_context meal)
              ~is_error:false )
      | Error reason ->
          ( model,
            answer_all calls ~is_error:true
              ~text:("The card could not read the meal: " ^ reason) ))
  | Call_failed (Reload, message), Showing meal
    when String.equal message missing_meal ->
      ( { model with phase = Deleted meal; refreshes = [] },
        answer_all model.refreshes ~is_error:false
          ~text:(Ui_meal_view.deleted_meal_shown meal) )
  | Call_failed (Reload, message), _ ->
      ( { model with refreshes = [] },
        answer_all model.refreshes ~is_error:true
          ~text:("The card could not read the meal: " ^ message) )
  | Tool_result { is_error = true; text; _ }, _ ->
      ({ model with phase = Unavailable text }, [])
  | Tool_result { structured_content = Some json; _ }, _ -> (
      let model = show model json in
      match model.phase with
      | Showing meal -> (model, [ Offer_tools [ refresh_tool_for meal ] ])
      | _ -> (model, []))
  | Tool_result { structured_content = None; _ }, _ ->
      ({ model with phase = Unavailable "The result has no meal." }, [])
  | Tool_cancelled _, Waiting ->
      ({ model with phase = Unavailable "The request was cancelled." }, [])
  | Call_finished (Remove_item id, json), Showing before -> (
      match decode_meal json with
      | Error reason ->
          ( with_removal model id (Ui_action.failed reason (removal model id)),
            [] )
      | Ok after -> (
          let model =
            {
              model with
              phase = Showing after;
              removals = List.remove_assoc id model.removals;
            }
          in
          match
            List.find_opt
              (fun (item : Ui_meal.item) -> String.equal item.id id)
              before.items
          with
          | Some item ->
              ( model,
                [
                  Tell_model
                    (Ui_meal_view.removed_item_context ~before ~item ~after);
                ] )
          | None -> (model, [])))
  | Call_finished (Delete_meal, json), Showing meal -> (
      match Ui_meal.decode json with
      | Ok Deleted ->
          ( {
              model with
              phase = Deleted meal;
              deletion = Ui_action.succeeded model.deletion;
            },
            [ Tell_model (Ui_meal_view.deleted_meal_context meal) ] )
      | _ ->
          ( {
              model with
              deletion =
                Ui_action.failed "The meal may not have been deleted."
                  model.deletion;
            },
            [] ))
  | Call_failed (Remove_item id, message), _ ->
      (with_removal model id (Ui_action.failed message (removal model id)), [])
  | Call_failed (Delete_meal, message), _ ->
      ({ model with deletion = Ui_action.failed message model.deletion }, [])
  | _ -> (model, [])

let update model = function
  | Host event -> host model event
  | Toggle_editing -> ({ model with editing = not model.editing }, [])
  | Toggle_show_all -> ({ model with show_all = not model.show_all }, [])
  | Press_remove id -> (
      match model.phase with
      | Showing meal
        when can_remove_items meal
             && List.exists
                  (fun (item : Ui_meal.item) -> String.equal item.id id)
                  meal.items
             && not (busy model) ->
          let action, effects =
            press (removal model id)
              ~on_call:
                (Call_tool
                   ( Remove_item id,
                     "delete_meal_item",
                     `Assoc [ ("id", `String id) ] ))
              ~on_expiry:(fun number ->
                Removal_confirmation_expired (id, number))
          in
          (with_removal model id action, effects)
      | _ -> (model, []))
  | Press_delete -> (
      match model.phase with
      | Showing meal when not (busy model) ->
          let deletion, effects =
            press model.deletion
              ~on_call:
                (Call_tool
                   ( Delete_meal,
                     "delete_meal",
                     `Assoc [ ("id", `String meal.id) ] ))
              ~on_expiry:(fun number -> Deletion_confirmation_expired number)
          in
          ({ model with deletion }, effects)
      | _ -> (model, []))
  | Removal_confirmation_expired (id, number) ->
      ( with_removal model id
          (Ui_action.confirmation_expired number (removal model id)),
        [] )
  | Deletion_confirmation_expired number ->
      ( {
          model with
          deletion = Ui_action.confirmation_expired number model.deletion;
        },
        [] )
